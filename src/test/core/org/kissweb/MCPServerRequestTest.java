package org.kissweb;

import jakarta.servlet.ReadListener;
import jakarta.servlet.ServletInputStream;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import org.junit.jupiter.api.Test;
import org.kissweb.json.JSONArray;
import org.kissweb.json.JSONObject;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.lang.reflect.Proxy;
import java.nio.charset.StandardCharsets;

import static org.junit.jupiter.api.Assertions.*;

/** Content types accepted, and what an error tells the caller. */
class MCPServerRequestTest {

    private static class Server extends MCPServerBase {
        @Override protected String getServerName() { return "t"; }
        @Override protected String getServerVersion() { return "1"; }
        @Override protected JSONArray listTools() { return new JSONArray(); }
        @Override protected boolean authenticate(HttpServletRequest q, HttpServletResponse r) { return true; }
        @Override protected JSONObject callTool(String name, JSONObject args) {
            throw new IllegalStateException("password for db is hunter2");
        }
    }

    /** A body of the given length, then end; counts what was read. */
    private static final class Body extends ServletInputStream {
        private final InputStream in;
        long read;
        Body(InputStream in) { this.in = in; }
        @Override public int read() throws IOException {
            final int b = in.read();
            if (b >= 0) read++;
            return b;
        }
        @Override public int read(byte[] b, int off, int len) throws IOException {
            final int n = in.read(b, off, len);
            if (n > 0) read += n;
            return n;
        }
        @Override public boolean isFinished() { return false; }
        @Override public boolean isReady() { return true; }
        @Override public void setReadListener(ReadListener l) { }
    }

    private static int status;

    private static String post(String contentType, String body) throws Exception {
        return post(new Server(), contentType, new Body(new ByteArrayInputStream(body.getBytes(StandardCharsets.UTF_8))), -1);
    }

    private static String post(Server server, String contentType, Body body, long declaredLength) throws Exception {
        status = 200;
        final StringWriter out = new StringWriter();
        final HttpServletRequest request = (HttpServletRequest) Proxy.newProxyInstance(
                MCPServerRequestTest.class.getClassLoader(), new Class<?>[]{HttpServletRequest.class}, (p, m, a) -> {
                    if ("getContentType".equals(m.getName()))
                        return contentType;
                    if ("getContentLengthLong".equals(m.getName()))
                        return declaredLength;
                    return "getInputStream".equals(m.getName()) ? body : null;
                });
        final HttpServletResponse response = (HttpServletResponse) Proxy.newProxyInstance(
                MCPServerRequestTest.class.getClassLoader(), new Class<?>[]{HttpServletResponse.class}, (p, m, a) -> {
                    if ("setStatus".equals(m.getName()))
                        status = (Integer) a[0];
                    return "getWriter".equals(m.getName()) ? new PrintWriter(out, true) : null;
                });
        server.doPost(request, response);
        return out.toString();
    }

    private static final String PING = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}";

    @Test
    void contentTypeParametersAndCaseAreAccepted() throws Exception {
        for (String type : new String[]{"application/json", "application/json; charset=utf-8",
                "Application/JSON", "application/json ;charset=UTF-8"})
            assertTrue(post(type, PING).contains("\"result\""), type);
        for (String type : new String[]{null, "", "text/plain", "application/jsonx", "application/json-rpc",
                "text/plain; a=application/json"})
            assertTrue(post(type, PING).contains("-32700"), String.valueOf(type));
    }

    @Test
    void oversizedBodiesAreRefused_withOrWithoutADeclaredLength() throws Exception {
        final Server small = new Server() {
            @Override protected long getMaxRequestBytes() { return 1000; }
        };
        // Declared too large: not read at all.
        Body body = new Body(new ByteArrayInputStream(new byte[5000]));
        assertTrue(post(small, "application/json", body, 5000).contains("-32600"));
        assertEquals(413, status);
        assertEquals(0, body.read);
        // Chunked and endless: reading stops just past the limit.
        body = new Body(new InputStream() {
            @Override public int read() { return 'a'; }
        });
        assertTrue(post(small, "application/json", body, -1).contains("-32600"));
        assertEquals(413, status);
        assertTrue(body.read <= 1000 + 8192, "read " + body.read);
        // At the limit is accepted.
        final String exact = PING + " ".repeat(1000 - PING.length());
        assertTrue(post(small, "application/json",
                new Body(new ByteArrayInputStream(exact.getBytes(StandardCharsets.UTF_8))), -1).contains("\"result\""));
    }

    @Test
    void defaultLimitTakesALargeBatch() {
        // 200 items of 16000 characters, each character escaped as a surrogate pair.
        assertTrue(new Server().getMaxRequestBytes() > 200L * 16_000 * 12);
    }

    @Test
    void internalErrorsDoNotReachTheCaller() throws Exception {
        final String reply = post("application/json",
                "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"x\"}}");
        assertTrue(reply.contains("-32603"));
        assertTrue(reply.contains("Internal error"));
        assertFalse(reply.contains("hunter2"));
        assertTrue(post("application/json", "{not json").contains("-32700"));
    }
}
