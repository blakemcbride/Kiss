package org.kissweb;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.kissweb.json.JSONObject;

import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import java.io.*;
import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.HashSet;
import java.util.Set;

/**
 * This class provides the base functionality for creating non-Kiss REST servers.
 * See <code>com.mycompany.RestServerExample</code> in the precompiled directory for an example.
 */
public abstract class RestServerBase extends HttpServlet {

    /**
     * Protected constructor for RestServerBase.
     * This constructor is intended to be called by subclasses.
     */
    protected RestServerBase() {
    }

    private static final Logger logger = LogManager.getLogger(RestServerBase.class);

    /**
     * Support for Basic Authentication.
     * <br><br>
     * The way basic authentication works is that the client uses a URL with the following format:<br>
     * <code>https://[username]:[password]@[full-URL]</code><br>
     * The <code>username</code> and <code>password</code> are validated against what is passed in.
     *
     * @param request the HTTP servlet request
     * @param response the HTTP servlet response
     * @param relm        whatever the client may require or null
     * @param userName the expected username for authentication
     * @param password the expected password for authentication
     * @return <code>true</code> means they passed authentication and <code>false</code> if they didn't
     */
    protected static boolean basicAuthenticate(HttpServletRequest request, HttpServletResponse response, String relm, String userName, String password) {
        final String authHeader = request.getHeader("Authorization");
        if (authHeader == null || !authHeader.startsWith("Basic ")) {
            logger.error("Unauthorized access");
            return false;
        }

        // Remove the "Basic " prefix
        final String base64Credentials = authHeader.substring("Basic ".length()).trim();

        // Decode the Base64 encoded header value
        final byte[] credDecoded = Base64.getDecoder().decode(base64Credentials);
        final String credentials = new String(credDecoded, StandardCharsets.UTF_8);
        if (credentials.isEmpty())
            return false;

        // credentials = username:password
        final String[] values = credentials.split(":", 2);
        if (values.length != 2)
            return false;
        final String user = values[0];
        final String passwd = values[1];
        if (userName == null || userName.isEmpty()) {
            logger.error("POSTMARK_USERNAME is not set");
            return false;
        }
        if (password == null || password.isEmpty()) {
            logger.error("POSTMARK_PASSWORD is not set");
            return false;
        }
         if (user.equals(userName) && passwd.equals(password))
             return true;
        // bad password or username
        response.setStatus(HttpServletResponse.SC_UNAUTHORIZED);
        if (relm != null && !relm.isEmpty())
            response.setHeader("WWW-Authenticate", "Basic realm=\"" + relm + "\"");
        return false;
    }

    /**
     * Get the body of the request as a string.
     *
     * @param request the HTTP servlet request
     * @return the request body as a string
     * @throws IOException if an I/O error occurs
     */
    protected static String getBodyString(HttpServletRequest request) throws IOException {
        final StringBuilder sb = new StringBuilder();
        final BufferedReader br = request.getReader();
        final char[] buf = new char[1024];
        while (true) {
            int n = br.read(buf);
            if (n == -1)
                break;
            sb.append(buf, 0, n);
        }
        br.close();
        return sb.toString();
    }

    /** The request body is larger than the limit given by the caller. */
    public static class RequestTooLargeException extends IOException {
        RequestTooLargeException(long maxBytes) {
            super("Request body exceeds " + maxBytes + " bytes");
        }
    }

    /**
     * Get the body of the request as a string, reading no more than a limit.
     * The declared length is checked first; a body without one (chunked) is
     * counted as it is read.
     *
     * @param request the HTTP servlet request
     * @param maxBytes the largest body accepted; 0 or less means unlimited
     * @return the request body as a string
     * @throws RequestTooLargeException if the body is larger than the limit
     * @throws IOException if an I/O error occurs
     */
    protected static String getBodyString(HttpServletRequest request, long maxBytes) throws IOException {
        if (maxBytes <= 0)
            return getBodyString(request);
        final String encoding = request.getCharacterEncoding();
        // The same decoding as getReader(), whose default is ISO-8859-1.
        return new String(getBodyBinary(request, maxBytes), encoding == null ? "ISO-8859-1" : encoding);
    }

    /**
     * Like {@link #getBodyJson(HttpServletRequest)}, reading no more than a limit.
     *
     * @param request the HTTP servlet request
     * @param maxBytes the largest body accepted; 0 or less means unlimited
     * @return the request body as a JSONObject, or null if not JSON
     * @throws RequestTooLargeException if the body is larger than the limit
     * @throws IOException if an I/O error occurs
     */
    protected static JSONObject getBodyJson(HttpServletRequest request, long maxBytes) throws IOException {
        if (isJsonContentType(request.getContentType()))
            return new JSONObject(getBodyString(request, maxBytes));
        else return null;
    }

    /**
     * Get the body of the request as a binary array, reading no more than a limit.
     *
     * @param request the HTTP servlet request
     * @param maxBytes the largest body accepted; 0 or less means unlimited
     * @return the request body as a byte array
     * @throws RequestTooLargeException if the body is larger than the limit
     * @throws IOException if an I/O error occurs
     */
    protected static byte[] getBodyBinary(HttpServletRequest request, long maxBytes) throws IOException {
        if (maxBytes <= 0)
            return getBodyBinary(request);
        if (request.getContentLengthLong() > maxBytes)
            throw new RequestTooLargeException(maxBytes);
        try (ByteArrayOutputStream buffer = new ByteArrayOutputStream();
             InputStream in = request.getInputStream()) {
            final byte[] chunk = new byte[8192];
            long total = 0;
            int n;
            while ((n = in.read(chunk)) != -1) {
                total += n;
                if (total > maxBytes)
                    throw new RequestTooLargeException(maxBytes);
                buffer.write(chunk, 0, n);
            }
            return buffer.toByteArray();
        }
    }

    /**
     * Get the body of the request as a JSON object.  If it's not JSON, return NULL.
     * The content type must be <code>application/json</code>, in any case, with
     * or without parameters such as <code>charset</code>.
     *
     * @param request the HTTP servlet request
     * @return the request body as a JSONObject, or null if not JSON
     * @throws IOException if an I/O error occurs
     */
    protected static JSONObject getBodyJson(HttpServletRequest request) throws IOException {
        if (isJsonContentType(request.getContentType()))
            return new JSONObject(getBodyString(request));
        else return null;
    }

    static boolean isJsonContentType(String contentType) {
        if (contentType == null)
            return false;
        final int semi = contentType.indexOf(';');
        final String type = semi < 0 ? contentType : contentType.substring(0, semi);
        return "application/json".equalsIgnoreCase(type.trim());
    }

    /**
     *  Get the body of the request as a binary array.
     *
     * @param request the HTTP servlet request
     * @return the request body as a byte array
     * @throws IOException if an I/O error occurs
     */
    protected static byte[] getBodyBinary(HttpServletRequest request) throws IOException {
        try (ByteArrayOutputStream buffer = new ByteArrayOutputStream()) {
            try (InputStream inputStream = request.getInputStream()) {
                byte[] tempBuffer = new byte[1024];
                int bytesRead;

                while ((bytesRead = inputStream.read(tempBuffer)) != -1)
                    buffer.write(tempBuffer, 0, bytesRead);
            }
            return buffer.toByteArray();
        }
    }

    /**
     * Set the response to a JSON object.
     *
     * @param response the HTTP servlet response
     * @param json the JSON object to send as response
     * @throws IOException if an I/O error occurs
     */
    protected static void setResponse(HttpServletResponse response, JSONObject json) throws IOException {
        response.setContentType("application/json");
        response.setCharacterEncoding("UTF-8");
        PrintWriter out = response.getWriter();
        out.print(json.toString(2));
        out.flush();
    }

    /**
     * Set the response to a string.
     *
     * @param response the HTTP servlet response
     * @param responseType like "text/plain", "text/html", "application/xml", etc.
     * @param resp the string response content
     * @throws IOException if an I/O error occurs
     */
    protected static void setResponse(HttpServletResponse response, String responseType, String resp) throws IOException {
        response.setContentType(responseType);
        response.setCharacterEncoding("UTF-8");
        PrintWriter out = response.getWriter();
        out.print(resp);
        out.flush();
    }

    /**
     * Set the response to a binary array.
     *
     * @param response the HTTP servlet response
     * @param responseType like "application/octet-stream", "image/jpeg", "audio/mpeg", "video/mp4", etc.
     * @param resp the binary response content
     * @throws IOException if an I/O error occurs
     */
    protected static void setResponse(HttpServletResponse response, String responseType, byte [] resp) throws IOException {
        response.setContentType(responseType);
        try (OutputStream out = response.getOutputStream()) {
            out.write(resp);
        }
    }

    private static final Set<String> TEXT_BASED_CONTENT_TYPES = new HashSet<>();

    static {
        // Common text-based content types
        TEXT_BASED_CONTENT_TYPES.add("text/plain");
        TEXT_BASED_CONTENT_TYPES.add("text/html");
        TEXT_BASED_CONTENT_TYPES.add("text/css");
        TEXT_BASED_CONTENT_TYPES.add("text/javascript");
        TEXT_BASED_CONTENT_TYPES.add("application/javascript");
        TEXT_BASED_CONTENT_TYPES.add("application/ecmascript");
        TEXT_BASED_CONTENT_TYPES.add("application/x-ecmascript");
        TEXT_BASED_CONTENT_TYPES.add("application/x-javascript");
        TEXT_BASED_CONTENT_TYPES.add("text/javascript1.0");
        TEXT_BASED_CONTENT_TYPES.add("text/javascript1.1");
        TEXT_BASED_CONTENT_TYPES.add("text/javascript1.2");
        TEXT_BASED_CONTENT_TYPES.add("text/javascript1.3");
        TEXT_BASED_CONTENT_TYPES.add("text/javascript1.4");
        TEXT_BASED_CONTENT_TYPES.add("text/javascript1.5");
        TEXT_BASED_CONTENT_TYPES.add("text/jscript");
        TEXT_BASED_CONTENT_TYPES.add("text/livescript");
        TEXT_BASED_CONTENT_TYPES.add("text/x-ecmascript");
        TEXT_BASED_CONTENT_TYPES.add("text/x-javascript");
        TEXT_BASED_CONTENT_TYPES.add("application/json");
        TEXT_BASED_CONTENT_TYPES.add("application/ld+json");
        TEXT_BASED_CONTENT_TYPES.add("application/xml");
        TEXT_BASED_CONTENT_TYPES.add("text/xml");
        TEXT_BASED_CONTENT_TYPES.add("application/x-xml");
        TEXT_BASED_CONTENT_TYPES.add("application/vnd.google-earth.kml+xml");
        TEXT_BASED_CONTENT_TYPES.add("application/vnd.google-earth.kmz");
        TEXT_BASED_CONTENT_TYPES.add("application/rdf+xml");
        TEXT_BASED_CONTENT_TYPES.add("application/rss+xml");
        TEXT_BASED_CONTENT_TYPES.add("application/soap+xml");
        TEXT_BASED_CONTENT_TYPES.add("application/xhtml+xml");
        TEXT_BASED_CONTENT_TYPES.add("application/xslt+xml");
        TEXT_BASED_CONTENT_TYPES.add("text/csv");
        TEXT_BASED_CONTENT_TYPES.add("text/tab-separated-values");
        TEXT_BASED_CONTENT_TYPES.add("text/vcard");
        TEXT_BASED_CONTENT_TYPES.add("text/vtt");
        TEXT_BASED_CONTENT_TYPES.add("text/turtle");
        TEXT_BASED_CONTENT_TYPES.add("text/n3");
        TEXT_BASED_CONTENT_TYPES.add("application/x-latex");
        TEXT_BASED_CONTENT_TYPES.add("application/x-tex");
        TEXT_BASED_CONTENT_TYPES.add("application/x-texinfo");
        TEXT_BASED_CONTENT_TYPES.add("text/markdown");
        TEXT_BASED_CONTENT_TYPES.add("text/yaml");
        TEXT_BASED_CONTENT_TYPES.add("application/yaml");
        TEXT_BASED_CONTENT_TYPES.add("text/x-yaml");
        TEXT_BASED_CONTENT_TYPES.add("application/sparql-results+xml");
        TEXT_BASED_CONTENT_TYPES.add("application/sql");
        TEXT_BASED_CONTENT_TYPES.add("application/x-httpd-php");
        TEXT_BASED_CONTENT_TYPES.add("application/x-httpd-php-source");
        TEXT_BASED_CONTENT_TYPES.add("application/x-httpd-php3");
        TEXT_BASED_CONTENT_TYPES.add("application/x-httpd-php3-preprocessed");
        TEXT_BASED_CONTENT_TYPES.add("application/x-httpd-php4");
        TEXT_BASED_CONTENT_TYPES.add("application/x-httpd-php5");
        TEXT_BASED_CONTENT_TYPES.add("text/sgml");
        TEXT_BASED_CONTENT_TYPES.add("text/richtext");
        TEXT_BASED_CONTENT_TYPES.add("text/coffeescript");
        TEXT_BASED_CONTENT_TYPES.add("text/less");
        TEXT_BASED_CONTENT_TYPES.add("text/scss");
        TEXT_BASED_CONTENT_TYPES.add("text/x-sass");
        TEXT_BASED_CONTENT_TYPES.add("text/x-scss");
        TEXT_BASED_CONTENT_TYPES.add("text/x-markdown");

        // Add other text-based types as necessary
    }

    /**
     * Determines if the given HTTP header ContentType is text.
     * This check is not conclusive.  It is merely likely.
     *
     * @param  contentType  the content type indicates the associated content is text
     * @return              true if the content type is text, false otherwise
     */
    public static boolean isTextContentType(String contentType) {
        return TEXT_BASED_CONTENT_TYPES.contains(contentType);
    }

    /**
     * Determines if the given HTTP header ContentType is binary.
     * This check is not conclusive.  It is merely a best-guess.
     *
     * @param  contentType  the content type indicates the associated content is binary
     * @return              true if the content type is binary, false otherwise
     */
    public static boolean isBinaryContentType(String contentType) {
        return !isTextContentType(contentType);
    }
}
