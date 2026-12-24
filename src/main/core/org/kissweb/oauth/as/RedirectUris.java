package org.kissweb.oauth.as;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

import java.net.URI;
import java.net.URISyntaxException;
import java.util.Locale;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Checks on client redirect URIs: what is always refused, and matching
 * against the optional {@code OAuthRedirectUriAllowList}.  Matching
 * compares parsed scheme, host, port and path, never a string prefix of
 * the whole URI.
 */
final class RedirectUris {

    private static final Logger logger = LogManager.getLogger(RedirectUris.class);

    private static final Set<String> DANGEROUS_SCHEMES =
            Set.of("javascript", "data", "vbscript", "file", "blob", "about");

    private static final Pattern IPV4_LOOPBACK = Pattern.compile(
            "127\\.(25[0-5]|2[0-4]\\d|1?\\d?\\d)\\.(25[0-5]|2[0-4]\\d|1?\\d?\\d)\\.(25[0-5]|2[0-4]\\d|1?\\d?\\d)");

    private RedirectUris() { }

    /**
     * Why a URI may not be registered.
     *
     * @param uri       the candidate
     * @param allowList the approved list, or null for no restriction
     * @return a description of the problem, or null if the URI is acceptable
     */
    static String registrationProblem(String uri, String allowList) {
        if (uri.contains("#"))
            return "must not contain a fragment";
        final URI u = parse(uri);
        if (u == null)
            return "is not a usable absolute URI";
        if ("http".equalsIgnoreCase(u.getScheme()) && !isLoopback(u.getHost()))
            return "must use https (http is accepted for loopback addresses only)";
        if (allowList != null && !isListed(u, allowList))
            return "is not on this server's approved list";
        return null;
    }

    /**
     * Whether /authorize may redirect to a registered URI.  Unlike
     * registration this does not require https, so that clients provisioned
     * by the application keep working.
     */
    static boolean isUsable(String uri, String allowList) {
        final URI u = parse(uri);
        return u != null && (allowList == null || isListed(u, allowList));
    }

    /** Whether a client may still be served: no list, or one of its URIs is on it. */
    static boolean isApproved(RegisteredClient client, String allowList) {
        return allowList == null
                || client.getRedirectUris().stream().anyMatch(uri -> isUsable(uri, allowList));
    }

    /** The URI as a Content-Security-Policy source, or null. */
    static String cspSource(String uri) {
        final URI u = parse(uri);
        if (u == null)
            return null;
        final String scheme = u.getScheme().toLowerCase(Locale.ROOT);
        final String host = u.getHost();
        if ((!"http".equals(scheme) && !"https".equals(scheme)) || host.startsWith("["))
            return scheme + ":";   // CSP has no syntax for an IPv6 literal
        return scheme + "://" + host + (u.getPort() < 0 ? "" : ":" + u.getPort());
    }

    /** Parse an absolute URI, returning null if it is malformed or dangerous. */
    private static URI parse(String uri) {
        if (uri == null || uri.isEmpty())
            return null;
        final URI u;
        try {
            u = new URI(uri);
        } catch (URISyntaxException e) {
            return null;
        }
        if (!u.isAbsolute() || u.getRawFragment() != null)
            return null;
        final String scheme = u.getScheme().toLowerCase(Locale.ROOT);
        if (DANGEROUS_SCHEMES.contains(scheme))
            return null;
        final String authority = u.getRawAuthority();
        if (authority != null && authority.indexOf('@') >= 0)
            return null;
        if (("http".equals(scheme) || "https".equals(scheme)) && u.getHost() == null)
            return null;
        return u;
    }

    private static boolean isLoopback(String host) {
        return host != null && ("localhost".equalsIgnoreCase(host) || "[::1]".equals(host)
                || IPV4_LOOPBACK.matcher(host).matches());
    }

    private static boolean isListed(URI u, String allowList) {
        for (String entry : allowList.split("[\\s,]+")) {
            if (entry.isEmpty())
                continue;
            final boolean prefix = entry.endsWith("/*");
            final URI e = parse(prefix ? entry.substring(0, entry.length() - 1) : entry);
            if (e == null || (prefix && (e.getHost() == null || e.getRawQuery() != null))) {
                logger.warn("Ignoring unusable OAuthRedirectUriAllowList entry: " + entry);
                continue;
            }
            if (matches(u, e, prefix))
                return true;
        }
        return false;
    }

    private static boolean matches(URI u, URI entry, boolean prefix) {
        if (!u.getScheme().equalsIgnoreCase(entry.getScheme()))
            return false;
        if (entry.getHost() == null)    // custom scheme without a host: exact only
            return !prefix && u.getRawSchemeSpecificPart().equals(entry.getRawSchemeSpecificPart());
        if (!entry.getHost().equalsIgnoreCase(u.getHost()) || port(u) != port(entry))
            return false;
        final String path = u.getRawPath();
        final String wanted = entry.getRawPath();
        if (!prefix) {
            return path.equals(wanted)
                    && java.util.Objects.equals(u.getRawQuery(), entry.getRawQuery());
        }
        if (u.getRawQuery() != null || !path.startsWith(wanted) || path.length() == wanted.length())
            return false;
        // Nothing a server could read as leaving the prefix: no encoding,
        // path parameters, backslashes, empty or dot segments.
        if (path.indexOf('%') >= 0 || path.indexOf(';') >= 0 || path.indexOf('\\') >= 0 || path.contains("//"))
            return false;
        for (String segment : path.split("/"))
            if (".".equals(segment) || "..".equals(segment))
                return false;
        return true;
    }

    private static int port(URI u) {
        if (u.getPort() >= 0)
            return u.getPort();
        if ("https".equalsIgnoreCase(u.getScheme()))
            return 443;
        return "http".equalsIgnoreCase(u.getScheme()) ? 80 : -1;
    }
}
