package org.kissweb.oauth.as;

import jakarta.servlet.ServletConfig;
import jakarta.servlet.ServletContext;
import jakarta.servlet.http.Cookie;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;

import java.io.BufferedReader;
import java.io.PrintWriter;
import java.io.StringReader;
import java.io.StringWriter;
import java.lang.reflect.InvocationHandler;
import java.lang.reflect.Proxy;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Minimal stand-ins for the servlet API, enough to drive the OAuth servlets. */
final class FakeHttp {

    static final class Request {
        final Map<String, String> params = new HashMap<>();
        final Map<String, String> headers = new HashMap<>();
        final List<Cookie> cookies = new ArrayList<>();
        String contextPath = "";
        String remoteAddr = "192.0.2.1";
        String body = "";
        boolean secure;

        Request param(String k, String v) { params.put(k, v); return this; }

        HttpServletRequest proxy() {
            return make(HttpServletRequest.class, (p, m, a) -> {
                switch (m.getName()) {
                    case "getParameter":   return params.get((String) a[0]);
                    case "getHeader":      return headers.get((String) a[0]);
                    case "getCookies":     return cookies.isEmpty() ? null : cookies.toArray(new Cookie[0]);
                    case "getContextPath": return contextPath;
                    case "getRemoteAddr":  return remoteAddr;
                    case "getReader":      return new BufferedReader(new StringReader(body));
                    case "isSecure":       return secure;
                    case "getRequestURL":  return new StringBuffer("http://localhost" + contextPath + "/oauth/authorize");
                    default:               return null;
                }
            });
        }
    }

    static final class Response {
        int status = 200;
        String redirect;
        final Map<String, List<String>> headers = new LinkedHashMap<>();
        final List<Cookie> cookies = new ArrayList<>();
        private final StringWriter body = new StringWriter();

        String body() { return body.toString(); }

        Cookie cookie(String namePrefix) {
            for (Cookie c : cookies)
                if (c.getName().startsWith(namePrefix))
                    return c;
            return null;
        }

        @SuppressWarnings("unchecked")
        HttpServletResponse proxy() {
            return make(HttpServletResponse.class, (p, m, a) -> {
                switch (m.getName()) {
                    case "setStatus":    status = (Integer) a[0]; return null;
                    case "sendError":    status = (Integer) a[0]; return null;
                    case "sendRedirect": status = 302; redirect = (String) a[0]; return null;
                    case "addCookie":    cookies.add((Cookie) a[0]); return null;
                    case "getWriter":    return new PrintWriter(body, true);
                    case "setHeader":
                        headers.put((String) a[0], new ArrayList<>(List.of((String) a[1])));
                        return null;
                    case "addHeader":
                        headers.computeIfAbsent((String) a[0], k -> new ArrayList<>()).add((String) a[1]);
                        return null;
                    case "getHeaders":   return new ArrayList<>(headers.getOrDefault((String) a[0], List.of()));
                    default:             return null;
                }
            });
        }
    }

    static ServletConfig servletConfig() {
        final ServletContext ctx = make(ServletContext.class, (p, m, a) -> null);
        return make(ServletConfig.class, (p, m, a) -> "getServletContext".equals(m.getName()) ? ctx : null);
    }

    private static <T> T make(Class<T> type, InvocationHandler h) {
        return type.cast(Proxy.newProxyInstance(FakeHttp.class.getClassLoader(), new Class<?>[]{type}, (p, m, a) -> {
            final Object r = h.invoke(p, m, a);
            if (r == null && m.getReturnType() == boolean.class)
                return false;
            if (r == null && m.getReturnType() == int.class)
                return 0;
            return r;
        }));
    }
}
