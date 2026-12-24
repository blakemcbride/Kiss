package org.kissweb.oauth.as;

import jakarta.servlet.ServletContext;
import jakarta.servlet.annotation.WebServlet;
import jakarta.servlet.http.Cookie;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

import java.io.IOException;
import java.io.InputStream;
import java.io.PrintWriter;
import java.net.URI;
import java.net.URISyntaxException;
import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.security.SecureRandom;
import java.util.Base64;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Scanner;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;

/**
 * The OAuth 2.1 authorization endpoint.  Handles the authorization-code
 * flow with mandatory PKCE.
 * <br><br>
 * <h2>Flow</h2>
 * <ol>
 *   <li>GET {@code /oauth/authorize?response_type=code&client_id=...} ---
 *       the AS validates the request, picks a flow id, then renders the
 *       login page (if the user has no session) or the consent page (if
 *       they do).</li>
 *   <li>POST {@code /oauth/authorize} with {@code stage=login&flow=...&username=...&password=...}
 *       --- the AS calls {@link UserAuthenticator}.  On success it sets a
 *       session cookie and renders the consent page; on failure it
 *       re-renders the login page with an error.</li>
 *   <li>POST {@code /oauth/authorize} with {@code stage=consent&flow=...&decision=allow|deny}
 *       --- the AS either generates an authorization code and redirects
 *       to the client's {@code redirect_uri} carrying the code and the
 *       {@code state} parameter, or redirects with
 *       {@code error=access_denied}.</li>
 * </ol>
 * <h2>Browser binding</h2>
 * Each flow sets its own HttpOnly, SameSite=Lax cookie
 * ({@code oauth_flow_<flow id>}).  Every POST must present it, so a flow
 * can only be completed in the browser that started it.
 * <h2>Limits</h2>
 * Pending sign-ins, sessions, and codes are capped in total and per
 * connection address.  At a cap the new one is refused; one already under
 * way is never displaced.
 * <h2>Second sign-in step</h2>
 * When a {@link SecondFactorProvider} is registered, a
 * {@code stage=code} step sits between login and consent.
 * <h2>Templates</h2>
 * The login, code, and consent pages have minimal built-in HTML.  Applications
 * override them by placing replacement files at
 * {@code src/main/frontend/oauth/login.html} and
 * {@code .../consent.html} and {@code .../code.html}.  Placeholders are {@code &#123;name&#125;}
 * markers; see the default templates in the classpath at
 * {@code org/kissweb/oauth/as/templates/} for the supported names.
 * <h2>Sessions</h2>
 * After a successful login, the AS sets a session cookie
 * ({@code oauth_session}) scoped to {@code <context path>/oauth/} with a TTL from
 * {@code OAuthSessionTtlSeconds} (0 disables session reuse).  Subsequent {@code /authorize} calls
 * from the same browser skip the login step.  Session state is held in
 * memory only --- restarts simply force everyone to log in again.
 */
@WebServlet(urlPatterns = "/oauth/authorize")
public class AuthorizationServlet extends HttpServlet {

    private static final Logger logger = LogManager.getLogger(AuthorizationServlet.class);

    private static final String SESSION_COOKIE = "oauth_session";
    private static final String FLOW_COOKIE_PREFIX = "oauth_flow_";
    private static final int FLOW_TTL_SECONDS = 600;   // 10 min for the user to log in + click Allow
    private static final int CODE_DIGITS = 6;

    //  Longest request parameters kept in memory for a pending sign-in.
    private static final int MAX_STATE_CHARS     = 4096;
    private static final int MAX_SCOPE_CHARS     = 2048;
    private static final int MAX_NONCE_CHARS     = 512;
    private static final int MAX_RESOURCE_CHARS  = 2048;
    private static final int MAX_CHALLENGE_CHARS = 128;
    private static final SecureRandom random = new SecureRandom();

    /**
     * Code delivery runs off the request thread so that the response time
     * does not show whether a code was sent.
     */
    private static final ThreadPoolExecutor codeSender = newCodeSender();

    private static ThreadPoolExecutor newCodeSender() {
        final ThreadPoolExecutor e = new ThreadPoolExecutor(2, 2, 30, TimeUnit.SECONDS,
                new LinkedBlockingQueue<>(100), r -> {
            final Thread t = new Thread(r, "oauth-code-sender");
            t.setDaemon(true);
            return t;
        });
        e.allowCoreThreadTimeOut(true);
        return e;
    }

    private static final ConcurrentHashMap<String, PendingAuthorization> flows    = new ConcurrentHashMap<>();
    private static final ConcurrentHashMap<String, String>               sessions = new ConcurrentHashMap<>(); // session_id -> user_sub
    private static final ConcurrentHashMap<String, Long>                 sessionExpiries = new ConcurrentHashMap<>();
    private static final ConcurrentHashMap<String, String>               sessionAddresses = new ConcurrentHashMap<>();

    /** Forget all pending sign-ins and sessions.  Intended for tests. */
    static void resetPending() {
        flows.clear();
        sessions.clear();
        sessionExpiries.clear();
        sessionAddresses.clear();
        userClaimsBySession.clear();
    }

    /** Default constructor for servlet container instantiation. */
    public AuthorizationServlet() { }

    @Override
    protected void doGet(HttpServletRequest request, HttpServletResponse response) throws IOException {
        prune();
        if (!AuthorizationServerConfig.get().isEnabled()) {
            response.sendError(HttpServletResponse.SC_NOT_FOUND);
            return;
        }
        if (AsExtensions.getUserAuthenticator() == null) {
            renderInfo(response, HttpServletResponse.SC_INTERNAL_SERVER_ERROR,
                    "OAuth AS is not fully configured",
                    "No UserAuthenticator has been registered.  Add one in KissInit.groovy "
                            + "via AsExtensions.setUserAuthenticator(...).");
            return;
        }

        // 1. Validate the request.
        final String responseType = nullToEmpty(request.getParameter("response_type"));
        final String clientId     = request.getParameter("client_id");
        final String redirectUri  = request.getParameter("redirect_uri");
        final String state        = nullToEmpty(request.getParameter("state"));
        final String scope        = nullToEmpty(request.getParameter("scope"));
        final String challenge    = request.getParameter("code_challenge");
        final String challengeMth = nullToEmpty(request.getParameter("code_challenge_method"));
        final String audience     = request.getParameter("resource");           // RFC 8707
        final String nonce        = request.getParameter("nonce");

        // Nothing may be redirected until the client and redirect_uri are
        // known to be good; otherwise this endpoint is an open redirector.
        if (clientId == null || clientId.isEmpty()) {
            renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Bad Request",
                    "client_id is required");
            return;
        }
        final RegisteredClient client = ClientStore.get().get(clientId);
        if (client == null) {
            renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Unknown client",
                    "No client is registered with id '" + escapeHtml(clientId) + "'");
            return;
        }
        if (redirectUri == null || !client.hasRedirectUri(redirectUri)) {
            renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Invalid redirect_uri",
                    "The supplied redirect_uri is not registered for this client.");
            return;
        }
        final AuthorizationServerConfig cfg = AuthorizationServerConfig.get();
        if (!RedirectUris.isUsable(redirectUri, cfg.getRedirectUriAllowList())) {
            logger.warn("Refused redirect_uri of client " + clientId + ": " + redirectUri);
            renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Invalid redirect_uri",
                    "The supplied redirect_uri is not permitted by this server.");
            return;
        }
        // From here on, errors can be reported by redirecting back to the client.
        if (state.length() > MAX_STATE_CHARS) {
            redirectError(response, redirectUri, "", "invalid_request", "state is too long");
            return;
        }
        if (scope.length() > MAX_SCOPE_CHARS || nonce != null && nonce.length() > MAX_NONCE_CHARS
                || audience != null && audience.length() > MAX_RESOURCE_CHARS
                || challenge != null && challenge.length() > MAX_CHALLENGE_CHARS) {
            redirectError(response, redirectUri, state, "invalid_request", "A request parameter is too long");
            return;
        }
        if (!"code".equals(responseType)) {
            redirectError(response, redirectUri, state, "unsupported_response_type",
                    "Only response_type=code is supported");
            return;
        }
        if (!client.getAllowedGrantTypes().contains("authorization_code")) {
            redirectError(response, redirectUri, state, "unauthorized_client",
                    "Client is not allowed to use authorization_code grant");
            return;
        }
        if (challenge == null || challenge.isEmpty()) {
            redirectError(response, redirectUri, state, "invalid_request",
                    "code_challenge is required (PKCE)");
            return;
        }
        if (!PkceValidator.METHOD_S256.equals(challengeMth)) {
            redirectError(response, redirectUri, state, "invalid_request",
                    "code_challenge_method must be S256");
            return;
        }
        final Set<String> requested = parseScopes(scope);
        for (String s : requested) {
            if (!client.getAllowedScopes().contains(s)) {
                redirectError(response, redirectUri, state, "invalid_scope",
                        "Client is not permitted to request scope: " + s);
                return;
            }
        }

        // 2. Create a flow record.
        final String flowId = newRandom(16);
        final PendingAuthorization pending = new PendingAuthorization(
                flowId, clientId, redirectUri, requested, audience, state, challenge, challengeMth, nonce,
                newRandom(32), RateLimiter.addressKey(request.getRemoteAddr()), FLOW_TTL_SECONDS);
        if (!addFlow(pending)) {
            logger.warn("Refused a sign-in from " + request.getRemoteAddr() + ": too many are pending");
            renderInfo(response, HttpServletResponse.SC_SERVICE_UNAVAILABLE, "Too many sign-ins",
                    "Too many sign-ins are in progress.  Please try again in a few minutes.");
            return;
        }
        setFlowCookie(request, response, pending);

        // 3. If user already has a session, jump to consent; else show login.
        final AuthenticatedUser existing = getAuthenticatedUserForRequest(request);
        if (existing != null) {
            pending.authenticatedUser = existing;
            renderConsent(request, response, pending, client, null);
        } else {
            renderLogin(request, response, pending, client, null);
        }
    }

    /** Add a flow unless a cap is reached.  Live flows are never displaced. */
    private static boolean addFlow(PendingAuthorization pending) {
        final AuthorizationServerConfig cfg = AuthorizationServerConfig.get();
        synchronized (flows) {
            flows.values().removeIf(p -> p.expiresAtEpochSeconds <= nowSeconds());
            if (cfg.getMaxPendingSignIns() > 0 && flows.size() >= cfg.getMaxPendingSignIns())
                return false;
            if (cfg.getMaxPendingSignInsPerAddress() > 0
                    && flows.values().stream().filter(p -> p.address.equals(pending.address)).count()
                    >= cfg.getMaxPendingSignInsPerAddress())
                return false;
            flows.put(pending.flowId, pending);
            return true;
        }
    }

    @Override
    protected void doPost(HttpServletRequest request, HttpServletResponse response) throws IOException {
        prune();
        if (!AuthorizationServerConfig.get().isEnabled()) {
            response.sendError(HttpServletResponse.SC_NOT_FOUND);
            return;
        }

        final String flowId = request.getParameter("flow");
        final PendingAuthorization pending = flowId == null ? null : flows.get(flowId);
        if (pending == null) {
            renderExpired(response);
            return;
        }
        // Checked before anything else touches the flow, so that another
        // browser can neither advance it nor use up its attempts.
        if (!isFromStartingBrowser(request, pending)) {
            logger.warn("Refused authorization POST without the flow's browser cookie");
            renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Session expired",
                    "This sign-in was not started in this browser, or cookies are disabled.  "
                            + "Please return to your application and try again.");
            return;
        }
        // One request at a time per flow: attempts are counted exactly and
        // a flow can issue only one authorization code.
        synchronized (pending) {
            if (flows.get(flowId) != pending) {
                renderExpired(response);
                return;
            }
            if (pending.expiresAtEpochSeconds <= nowSeconds()) {
                endFlow(request, response, pending);
                renderExpired(response);
                return;
            }
            final RegisteredClient client = ClientStore.get().get(pending.clientId);
            if (client == null) {
                endFlow(request, response, pending);
                renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Unknown client",
                        "The client for this authorization is no longer registered.");
                return;
            }

            final String stage = nullToEmpty(request.getParameter("stage"));
            switch (stage) {
                case "login":   handleLoginSubmit(request, response, pending, client);   return;
                case "code":    handleCodeSubmit(request, response, pending, client);    return;
                case "consent": handleConsentSubmit(request, response, pending, client); return;
                default:
                    renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Bad Request",
                            "Missing or invalid 'stage' parameter.");
            }
        }
    }

    // ==================================================================
    // Stage handlers
    // ==================================================================

    private void handleLoginSubmit(HttpServletRequest request,
                                   HttpServletResponse response,
                                   PendingAuthorization pending,
                                   RegisteredClient client) throws IOException {
        final SecondFactorProvider secondFactor = AsExtensions.getSecondFactorProvider();
        // Going back to the password step would reset the code attempts.
        if (pending.awaitingCode) {
            renderCode(request, response, pending, client, null);
            return;
        }
        final String username = nullToEmpty(request.getParameter("username"));
        final String password = nullToEmpty(request.getParameter("password"));

        final UserAuthenticator authenticator = AsExtensions.getUserAuthenticator();
        AuthenticatedUser user = null;
        try {
            user = authenticator.authenticate(username, password, request);
        } catch (RuntimeException e) {
            logger.error("UserAuthenticator threw during login", e);
        }

        if (secondFactor != null) {
            pending.authenticatedUser = null;
            if (user != null || concealsPasswordResult(secondFactor)) {
                startCodeStep(request, response, pending, secondFactor, user);
                renderCode(request, response, pending, client, null);
                return;
            }
        }
        if (user == null) {
            renderLogin(request, response, pending, client, "Invalid username or password.");
            return;
        }
        completeLogin(request, response, pending, client, user);
    }

    private void handleCodeSubmit(HttpServletRequest request,
                                  HttpServletResponse response,
                                  PendingAuthorization pending,
                                  RegisteredClient client) throws IOException {
        if (!pending.awaitingCode) {
            renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Bad Request",
                    "No code is expected for this sign-in.");
            return;
        }
        if (pending.codeExpiresAtEpochSeconds <= nowSeconds()) {
            endFlow(request, response, pending);
            renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Code expired",
                    "The sign-in code has expired.  Please return to your application and try again.");
            return;
        }
        pending.codeAttempts++;
        final String entered = nullToEmpty(request.getParameter("code")).trim();
        // The hash is compared even when no user is behind the flow, so the
        // two cases do the same work.
        final boolean matches = MessageDigest.isEqual(pending.codeHash, hashCode(pending.codeSalt, entered));
        final AuthenticatedUser user = pending.codeUser;
        if (matches && user != null) {
            pending.awaitingCode = false;
            pending.codeUser = null;
            pending.codeHash = null;       // single use
            pending.codeSalt = null;
            completeLogin(request, response, pending, client, user);
            return;
        }
        final SecondFactorProvider secondFactor = AsExtensions.getSecondFactorProvider();
        if (user != null && secondFactor != null) {
            try {
                secondFactor.codeRejected(user, request.getRemoteAddr());
            } catch (RuntimeException e) {
                logger.error("SecondFactorProvider.codeRejected threw", e);
            }
        }
        if (pending.codeAttempts >= AuthorizationServerConfig.get().getSecondFactorMaxAttempts()) {
            endFlow(request, response, pending);
            renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Too many attempts",
                    "Too many incorrect codes.  Please return to your application and try again.");
            return;
        }
        renderCode(request, response, pending, client, "Incorrect code.");
    }

    private static boolean concealsPasswordResult(SecondFactorProvider secondFactor) {
        try {
            return secondFactor.concealPasswordResult();
        } catch (RuntimeException e) {
            logger.error("SecondFactorProvider.concealPasswordResult threw", e);
            return true;
        }
    }

    /**
     * Move the flow to the code step.  A code is generated whether or not
     * the password was accepted; it is delivered only when it was.
     */
    private void startCodeStep(HttpServletRequest request,
                               HttpServletResponse response,
                               PendingAuthorization pending,
                               SecondFactorProvider secondFactor,
                               AuthenticatedUser user) {
        final String code = String.format("%0" + CODE_DIGITS + "d", random.nextInt((int) Math.pow(10, CODE_DIGITS)));
        final byte[] salt = new byte[16];
        random.nextBytes(salt);
        final int ttl = AuthorizationServerConfig.get().getSecondFactorCodeTtlSeconds();

        pending.awaitingCode = true;
        pending.codeUser = user;
        pending.codeSalt = salt;
        pending.codeHash = hashCode(salt, code);
        pending.codeAttempts = 0;
        pending.codeExpiresAtEpochSeconds = nowSeconds() + ttl;
        // Leave time to read the code and then answer the consent page.
        pending.expiresAtEpochSeconds = Math.max(pending.expiresAtEpochSeconds, pending.codeExpiresAtEpochSeconds + 60);
        setFlowCookie(request, response, pending);

        if (user == null)
            return;
        final String address = request.getRemoteAddr();
        try {
            codeSender.execute(() -> {
                try {
                    secondFactor.deliverCode(user, code, address);
                } catch (Throwable e) {
                    logger.error("SecondFactorProvider.deliverCode failed", e);
                }
            });
        } catch (RejectedExecutionException e) {
            logger.error("Sign-in code not sent: too many deliveries are waiting");
        }
    }

    private void completeLogin(HttpServletRequest request,
                               HttpServletResponse response,
                               PendingAuthorization pending,
                               RegisteredClient client,
                               AuthenticatedUser user) throws IOException {
        final int sessionTtl = AuthorizationServerConfig.get().getSessionTtlSeconds();
        final String sessionId = sessionTtl > 0
                ? addSession(user, RateLimiter.addressKey(request.getRemoteAddr()), sessionTtl) : null;
        // At a cap there is simply no session: this sign-in still proceeds.
        if (sessionId != null) {
            final Cookie cookie = new Cookie(SESSION_COOKIE, sessionId);
            cookie.setPath(cookiePath(request));
            cookie.setHttpOnly(true);
            cookie.setSecure(request.isSecure());
            cookie.setAttribute("SameSite", "Lax");
            cookie.setMaxAge(sessionTtl);
            response.addCookie(cookie);
        }

        pending.authenticatedUser = user;
        renderConsent(request, response, pending, client, null);
    }

    private static synchronized String addSession(AuthenticatedUser user, String address, int ttl) {
        final AuthorizationServerConfig cfg = AuthorizationServerConfig.get();
        pruneSessions();
        if (cfg.getMaxPendingSignIns() > 0 && sessions.size() >= cfg.getMaxPendingSignIns())
            return null;
        if (cfg.getMaxPendingSignInsPerAddress() > 0
                && sessionAddresses.values().stream().filter(address::equals).count()
                >= cfg.getMaxPendingSignInsPerAddress())
            return null;
        final String sessionId = newRandom(24);
        sessions.put(sessionId, user.getSubject());
        sessionExpiries.put(sessionId, nowSeconds() + ttl);
        sessionAddresses.put(sessionId, address);
        // Also keep a per-session copy of the extra claims we want to ride along.
        userClaimsBySession.put(sessionId, user);
        return sessionId;
    }

    private static void pruneSessions() {
        final long now = nowSeconds();
        sessionExpiries.entrySet().removeIf(e -> e.getValue() <= now);
        for (String id : new java.util.ArrayList<>(sessions.keySet()))
            if (!sessionExpiries.containsKey(id)) {
                sessions.remove(id);
                sessionAddresses.remove(id);
                userClaimsBySession.remove(id);
            }
    }

    // ==================================================================
    // Browser binding
    // ==================================================================

    private static String cookiePath(HttpServletRequest request) {
        return nullToEmpty(request.getContextPath()) + "/oauth/";
    }

    private static Cookie flowCookie(HttpServletRequest request, PendingAuthorization pending, String value, int maxAge) {
        final Cookie cookie = new Cookie(FLOW_COOKIE_PREFIX + pending.flowId, value);
        cookie.setPath(cookiePath(request));
        cookie.setHttpOnly(true);
        cookie.setSecure(request.isSecure());
        cookie.setAttribute("SameSite", "Lax");
        cookie.setMaxAge(maxAge);
        return cookie;
    }

    private static void setFlowCookie(HttpServletRequest request, HttpServletResponse response,
                                      PendingAuthorization pending) {
        final int maxAge = (int) Math.max(1, pending.expiresAtEpochSeconds - nowSeconds());
        response.addCookie(flowCookie(request, pending, pending.browserToken, maxAge));
    }

    private static boolean isFromStartingBrowser(HttpServletRequest request, PendingAuthorization pending) {
        final Cookie[] cookies = request.getCookies();
        if (cookies == null)
            return false;
        final String name = FLOW_COOKIE_PREFIX + pending.flowId;
        final byte[] expected = pending.browserToken.getBytes(StandardCharsets.UTF_8);
        boolean found = false;
        for (Cookie c : cookies)
            if (name.equals(c.getName()) && c.getValue() != null)
                found |= MessageDigest.isEqual(expected, c.getValue().getBytes(StandardCharsets.UTF_8));
        return found;
    }

    /** Discard a flow and its cookie.  Call before writing the response body. */
    private static void endFlow(HttpServletRequest request, HttpServletResponse response,
                                PendingAuthorization pending) {
        flows.remove(pending.flowId);
        response.addCookie(flowCookie(request, pending, "", 0));
    }

    private void handleConsentSubmit(HttpServletRequest request,
                                     HttpServletResponse response,
                                     PendingAuthorization pending,
                                     RegisteredClient client) throws IOException {
        if (pending.awaitingCode) {
            // The code step cannot be skipped by posting this one.
            renderCode(request, response, pending, client, "Please enter your sign-in code first.");
            return;
        }
        if (pending.authenticatedUser == null) {
            // No user logged in for this flow --- shouldn't happen via the
            // normal UI, but treat defensively.
            renderLogin(request, response, pending, client, "Please sign in first.");
            return;
        }
        final String decision = nullToEmpty(request.getParameter("decision"));
        if (!"allow".equals(decision)) {
            // User clicked Deny (or anything other than Allow).
            endFlow(request, response, pending);
            redirectError(response, pending.redirectUri, pending.state, "access_denied",
                    "The user denied the authorization request.");
            return;
        }

        // Generate and store the authorization code, then redirect back to
        // the client with code + state.
        final String code = TokenIssuer.issueAuthorizationCodeValue();
        final long expiresAt = System.currentTimeMillis() / 1000L
                + AuthorizationServerConfig.get().getAuthCodeTtlSeconds();
        final AuthorizationCode authCode = new AuthorizationCode(
                code, pending.clientId, pending.authenticatedUser, pending.redirectUri,
                pending.requestedScopes, pending.audience, pending.codeChallenge,
                pending.codeChallengeMethod, pending.nonce, expiresAt);
        final AuthorizationServerConfig cfg = AuthorizationServerConfig.get();
        if (!AuthorizationCodeStore.get().tryStore(authCode, RateLimiter.addressKey(request.getRemoteAddr()),
                cfg.getMaxPendingSignIns(), cfg.getMaxPendingSignInsPerAddress())) {
            // The flow is kept, so the user can press Allow again shortly.
            renderConsent(request, response, pending, client, "The server is busy.  Please try again in a minute.");
            return;
        }
        try {
            ClientStore.get().markUsed(pending.clientId);
        } catch (IOException e) {
            logger.error(e.getMessage(), e);
        }
        endFlow(request, response, pending);

        final StringBuilder url = new StringBuilder(pending.redirectUri);
        url.append(pending.redirectUri.contains("?") ? '&' : '?');
        url.append("code=").append(urlEnc(code));
        if (!pending.state.isEmpty())
            url.append("&state=").append(urlEnc(pending.state));
        response.sendRedirect(url.toString());
    }

    // ==================================================================
    // Rendering
    // ==================================================================

    private void renderLogin(HttpServletRequest request,
                             HttpServletResponse response,
                             PendingAuthorization pending,
                             RegisteredClient client,
                             String errorMessage) throws IOException {
        final Map<String, String> vars = new LinkedHashMap<>();
        vars.put("asName",       escapeHtml(AsExtensions.getConsentProvider().getDisplayName()));
        vars.put("clientName",   escapeHtml(orFallback(client.getClientName(), client.getClientId())));
        vars.put("flowId",       escapeHtml(pending.flowId));
        vars.put("errorBlock",   errorMessage == null ? "" :
                "<div class=\"error\">" + escapeHtml(errorMessage) + "</div>");
        writeHtml(response, render(loadTemplate(request, "login.html", DEFAULT_LOGIN_HTML), vars));
    }

    private void renderCode(HttpServletRequest request,
                            HttpServletResponse response,
                            PendingAuthorization pending,
                            RegisteredClient client,
                            String errorMessage) throws IOException {
        final Map<String, String> vars = new LinkedHashMap<>();
        vars.put("asName",       escapeHtml(AsExtensions.getConsentProvider().getDisplayName()));
        vars.put("clientName",   escapeHtml(orFallback(client.getClientName(), client.getClientId())));
        vars.put("flowId",       escapeHtml(pending.flowId));
        vars.put("errorBlock",   errorMessage == null ? "" :
                "<div class=\"error\">" + escapeHtml(errorMessage) + "</div>");
        writeHtml(response, render(loadTemplate(request, "code.html", DEFAULT_CODE_HTML), vars));
    }

    private void renderConsent(HttpServletRequest request,
                               HttpServletResponse response,
                               PendingAuthorization pending,
                               RegisteredClient client,
                               String errorMessage) throws IOException {
        final ConsentProvider provider = AsExtensions.getConsentProvider();
        final StringBuilder scopeList = new StringBuilder();
        for (String s : pending.requestedScopes) {
            scopeList.append("<li><strong>").append(escapeHtml(s)).append("</strong> &mdash; ")
                     .append(escapeHtml(provider.describeScope(s))).append("</li>\n");
        }
        if (scopeList.length() == 0)
            scopeList.append("<li>(no specific scopes requested)</li>\n");

        final Map<String, String> vars = new LinkedHashMap<>();
        vars.put("asName",       escapeHtml(provider.getDisplayName()));
        vars.put("clientName",   escapeHtml(orFallback(client.getClientName(), client.getClientId())));
        vars.put("userSubject",  escapeHtml(pending.authenticatedUser.getSubject()));
        vars.put("flowId",       escapeHtml(pending.flowId));
        vars.put("scopeList",    scopeList.toString());
        vars.put("errorBlock",   errorMessage == null ? "" :
                "<div class=\"error\">" + escapeHtml(errorMessage) + "</div>");
        allowFormRedirect(response, pending.redirectUri);
        writeHtml(response, render(loadTemplate(request, "consent.html", DEFAULT_CONSENT_HTML), vars));
    }

    /**
     * The consent form's answer is a redirect to the client, and browsers
     * apply the CSP <code>form-action</code> directive to that redirect.
     * Where the framework's <code>form-action 'self'</code> policy is in
     * force, add the client's origin to it for this page only.
     */
    static void allowFormRedirect(HttpServletResponse response, String redirectUri) {
        final String source = RedirectUris.cspSource(redirectUri);
        if (source == null)
            return;
        final String header = "Content-Security-Policy";
        final java.util.Collection<String> policies = response.getHeaders(header);
        if (policies == null || policies.stream().noneMatch(p -> p.contains("form-action 'self'")))
            return;
        boolean first = true;
        for (String policy : new java.util.ArrayList<>(policies)) {
            final String updated = policy.replace("form-action 'self'", "form-action 'self' " + source);
            if (first)
                response.setHeader(header, updated);
            else
                response.addHeader(header, updated);
            first = false;
        }
    }

    private static void renderExpired(HttpServletResponse response) throws IOException {
        renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Session expired",
                "Your authorization session has expired.  Please return to your application and try again.");
    }

    private static void renderInfo(HttpServletResponse response, int status, String heading, String detail)
            throws IOException {
        response.setStatus(status);
        response.setContentType("text/html");
        response.setCharacterEncoding("UTF-8");
        try (PrintWriter w = response.getWriter()) {
            w.print("<!DOCTYPE html><html><head><title>");
            w.print(escapeHtml(heading));
            w.print("</title><style>body{font-family:sans-serif;max-width:560px;margin:60px auto;padding:20px;}h1{font-size:18px;color:#444;}</style></head><body><h1>");
            w.print(escapeHtml(heading));
            w.print("</h1><p>");
            w.print(escapeHtml(detail));
            w.print("</p></body></html>");
        }
    }

    private static void redirectError(HttpServletResponse response, String redirectUri, String state,
                                      String error, String description) throws IOException {
        if (redirectUri == null) {
            renderInfo(response, HttpServletResponse.SC_BAD_REQUEST, "Authorization error",
                    error + ": " + description);
            return;
        }
        final StringBuilder url = new StringBuilder(redirectUri);
        url.append(redirectUri.contains("?") ? '&' : '?');
        url.append("error=").append(urlEnc(error));
        if (description != null)
            url.append("&error_description=").append(urlEnc(description));
        if (state != null && !state.isEmpty())
            url.append("&state=").append(urlEnc(state));
        response.sendRedirect(url.toString());
    }

    // ==================================================================
    // Templates
    // ==================================================================

    /** Per-(template-name) cached resolved template content. */
    private static final ConcurrentHashMap<String, String> templateCache = new ConcurrentHashMap<>();

    /**
     * Load a template, preferring an app override at
     * {@code /oauth/<name>} (i.e. {@code src/main/frontend/oauth/<name>})
     * over the built-in default bundled in the framework JAR.
     */
    private String loadTemplate(HttpServletRequest request, String name, String fallback) {
        return templateCache.computeIfAbsent(name, n -> {
            // App-side override under the deployed web root?
            final ServletContext ctx = getServletContext();
            try (InputStream in = ctx.getResourceAsStream("/oauth/" + n)) {
                if (in != null) {
                    final String s = new Scanner(in, StandardCharsets.UTF_8).useDelimiter("\\A").next();
                    logger.info("Using app-provided " + n + " template from /oauth/" + n);
                    return s;
                }
            } catch (Exception e) {
                logger.warn("Failed to read app-provided " + n + " template: " + e.getMessage());
            }
            return fallback;
        });
    }

    private static String render(String template, Map<String, String> vars) {
        String out = template;
        for (Map.Entry<String, String> e : vars.entrySet())
            out = out.replace("{" + e.getKey() + "}", e.getValue());
        return out;
    }

    /** Cached per-session AuthenticatedUser so consent submit knows the extras to embed. */
    static final ConcurrentHashMap<String, AuthenticatedUser> userClaimsBySession = new ConcurrentHashMap<>();

    /**
     * Look up the {@link AuthenticatedUser} associated with the
     * session cookie on this request, if any.  Returns null if no
     * cookie, the cookie is unknown, or the session has expired
     * (in which case the session is cleaned up as a side effect).
     *
     * @param request the request
     * @return the cached user, or null if no valid session
     */
    static AuthenticatedUser getAuthenticatedUserForRequest(HttpServletRequest request) {
        if (AuthorizationServerConfig.get().getSessionTtlSeconds() <= 0)
            return null;
        final Cookie[] cookies = request.getCookies();
        if (cookies == null) return null;
        for (Cookie c : cookies) {
            if (!SESSION_COOKIE.equals(c.getName())) continue;
            final String id = c.getValue();
            final Long expires = sessionExpiries.get(id);
            if (expires == null || expires < System.currentTimeMillis() / 1000L) {
                sessions.remove(id);
                sessionExpiries.remove(id);
                sessionAddresses.remove(id);
                userClaimsBySession.remove(id);
                return null;
            }
            return userClaimsBySession.get(id);
        }
        return null;
    }

    // ==================================================================
    // House-keeping
    // ==================================================================

    static void prune() {
        final OAuthSqliteStore store = OAuthSqliteStore.get();
        flows.values().removeIf(p -> p.expiresAtEpochSeconds <= nowSeconds());
        if (!store.tryStartPrune())
            return;
        try {
            AuthorizationCodeStore.get().pruneExpired();
            RefreshTokenStore.get().pruneExpired();
            ClientStore.get().expireUnused(AuthorizationServerConfig.get().getUnusedClientTtlSeconds());
        } catch (IOException e) {
            logger.warn("Prune sweep failed: " + e.getMessage());
        }
        // In-process session expiries
        pruneSessions();
    }

    // ==================================================================
    // Helpers
    // ==================================================================

    private static long nowSeconds() {
        return System.currentTimeMillis() / 1000L;
    }

    private static byte[] hashCode(byte[] salt, String code) {
        try {
            final MessageDigest md = MessageDigest.getInstance("SHA-256");
            md.update(salt);
            return md.digest(code.getBytes(StandardCharsets.UTF_8));
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException(e);
        }
    }

    private static String urlEnc(String s) {
        return URLEncoder.encode(s == null ? "" : s, StandardCharsets.UTF_8);
    }

    private static String nullToEmpty(String s) {
        return s == null ? "" : s;
    }

    private static String orFallback(String s, String fallback) {
        return (s == null || s.isEmpty()) ? fallback : s;
    }

    private static String escapeHtml(String s) {
        if (s == null) return "";
        return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
                .replace("\"", "&quot;").replace("'", "&#39;");
    }

    private static Set<String> parseScopes(String scope) {
        if (scope == null || scope.isEmpty())
            return Collections.emptySet();
        final Set<String> out = new LinkedHashSet<>();
        for (String s : scope.split("\\s+"))
            if (!s.isEmpty())
                out.add(s);
        return out;
    }

    private static String newRandom(int bytes) {
        final byte[] buf = new byte[bytes];
        new SecureRandom().nextBytes(buf);
        return Base64.getUrlEncoder().withoutPadding().encodeToString(buf);
    }

    private static void writeHtml(HttpServletResponse response, String html) throws IOException {
        response.setStatus(HttpServletResponse.SC_OK);
        response.setContentType("text/html");
        response.setCharacterEncoding("UTF-8");
        // Under "no-referrer" a browser posts a form with "Origin: null",
        // which a CORS filter rejects.  Nothing is sent to other origins.
        response.setHeader("Referrer-Policy", "same-origin");
        response.setHeader("Cache-Control", "no-store");
        try (PrintWriter w = response.getWriter()) {
            w.print(html);
        }
    }

    private static String resolveOrigin(HttpServletRequest request) {
        try {
            final URI uri = new URI(request.getRequestURL().toString());
            return uri.getScheme() + "://" + uri.getAuthority();
        } catch (URISyntaxException e) {
            return "";
        }
    }

    // ==================================================================
    // Default templates (used when src/main/frontend/oauth/<name> absent)
    // ==================================================================

    private static final String DEFAULT_LOGIN_HTML =
            "<!DOCTYPE html>\n" +
            "<html lang=\"en\">\n" +
            "<head>\n" +
            "  <meta charset=\"UTF-8\">\n" +
            "  <title>Sign in</title>\n" +
            "  <style>\n" +
            "    body { font-family: -apple-system, system-ui, sans-serif; max-width: 420px; margin: 60px auto; padding: 28px; color: #222; }\n" +
            "    h1 { font-size: 20px; margin-top: 0; }\n" +
            "    .sub { color: #666; margin-bottom: 24px; }\n" +
            "    label { display: block; margin-bottom: 4px; font-size: 13px; color: #444; }\n" +
            "    input[type=text], input[type=password] { width: 100%; padding: 8px 10px; font-size: 14px; margin-bottom: 14px; border: 1px solid #ccc; border-radius: 4px; box-sizing: border-box; }\n" +
            "    button { padding: 10px 22px; font-size: 14px; cursor: pointer; background: #2563eb; color: #fff; border: none; border-radius: 4px; }\n" +
            "    button:hover { background: #1d4ed8; }\n" +
            "    .error { background: #fef2f2; border: 1px solid #fecaca; color: #991b1b; padding: 10px; border-radius: 4px; margin-bottom: 16px; font-size: 13px; }\n" +
            "  </style>\n" +
            "</head>\n" +
            "<body>\n" +
            "  <h1>Sign in to {asName}</h1>\n" +
            "  <p class=\"sub\"><strong>{clientName}</strong> is requesting access.</p>\n" +
            "  {errorBlock}\n" +
            "  <form method=\"POST\" action=\"authorize\" autocomplete=\"on\">\n" +
            "    <input type=\"hidden\" name=\"stage\" value=\"login\">\n" +
            "    <input type=\"hidden\" name=\"flow\" value=\"{flowId}\">\n" +
            "    <label for=\"u\">Username</label>\n" +
            "    <input id=\"u\" type=\"text\" name=\"username\" autocomplete=\"username\" autofocus required>\n" +
            "    <label for=\"p\">Password</label>\n" +
            "    <input id=\"p\" type=\"password\" name=\"password\" autocomplete=\"current-password\" required>\n" +
            "    <button type=\"submit\">Sign in</button>\n" +
            "  </form>\n" +
            "</body>\n" +
            "</html>\n";

    private static final String DEFAULT_CODE_HTML =
            "<!DOCTYPE html>\n" +
            "<html lang=\"en\">\n" +
            "<head>\n" +
            "  <meta charset=\"UTF-8\">\n" +
            "  <title>Enter your code</title>\n" +
            "  <style>\n" +
            "    body { font-family: -apple-system, system-ui, sans-serif; max-width: 420px; margin: 60px auto; padding: 28px; color: #222; }\n" +
            "    h1 { font-size: 20px; margin-top: 0; }\n" +
            "    .sub { color: #666; margin-bottom: 24px; }\n" +
            "    label { display: block; margin-bottom: 4px; font-size: 13px; color: #444; }\n" +
            "    input[type=text] { width: 100%; padding: 8px 10px; font-size: 14px; margin-bottom: 14px; border: 1px solid #ccc; border-radius: 4px; box-sizing: border-box; }\n" +
            "    button { padding: 10px 22px; font-size: 14px; cursor: pointer; background: #2563eb; color: #fff; border: none; border-radius: 4px; }\n" +
            "    button:hover { background: #1d4ed8; }\n" +
            "    .error { background: #fef2f2; border: 1px solid #fecaca; color: #991b1b; padding: 10px; border-radius: 4px; margin-bottom: 16px; font-size: 13px; }\n" +
            "  </style>\n" +
            "</head>\n" +
            "<body>\n" +
            "  <h1>Sign in to {asName}</h1>\n" +
            "  <p class=\"sub\">If your user name and password are correct, a sign-in code has been sent to you.</p>\n" +
            "  {errorBlock}\n" +
            "  <form method=\"POST\" action=\"authorize\" autocomplete=\"off\">\n" +
            "    <input type=\"hidden\" name=\"stage\" value=\"code\">\n" +
            "    <input type=\"hidden\" name=\"flow\" value=\"{flowId}\">\n" +
            "    <label for=\"c\">Code</label>\n" +
            "    <input id=\"c\" type=\"text\" name=\"code\" inputmode=\"numeric\" autocomplete=\"one-time-code\" autofocus required>\n" +
            "    <button type=\"submit\">Continue</button>\n" +
            "  </form>\n" +
            "</body>\n" +
            "</html>\n";

    private static final String DEFAULT_CONSENT_HTML =
            "<!DOCTYPE html>\n" +
            "<html lang=\"en\">\n" +
            "<head>\n" +
            "  <meta charset=\"UTF-8\">\n" +
            "  <title>Authorize</title>\n" +
            "  <style>\n" +
            "    body { font-family: -apple-system, system-ui, sans-serif; max-width: 480px; margin: 60px auto; padding: 28px; color: #222; }\n" +
            "    h1 { font-size: 20px; margin-top: 0; }\n" +
            "    .sub { color: #666; margin-bottom: 18px; }\n" +
            "    ul.scopes { padding-left: 0; list-style: none; margin: 18px 0 24px 0; }\n" +
            "    ul.scopes li { padding: 10px 12px; border: 1px solid #e5e7eb; border-radius: 4px; margin-bottom: 6px; font-size: 14px; }\n" +
            "    .who { font-size: 12px; color: #888; margin-bottom: 20px; }\n" +
            "    button { padding: 10px 22px; font-size: 14px; cursor: pointer; border: none; border-radius: 4px; margin-right: 8px; }\n" +
            "    .allow { background: #16a34a; color: #fff; } .allow:hover { background: #15803d; }\n" +
            "    .deny { background: #e5e7eb; color: #111; } .deny:hover { background: #d1d5db; }\n" +
            "    .error { background: #fef2f2; border: 1px solid #fecaca; color: #991b1b; padding: 10px; border-radius: 4px; margin-bottom: 16px; font-size: 13px; }\n" +
            "  </style>\n" +
            "</head>\n" +
            "<body>\n" +
            "  <h1>Authorize {clientName}</h1>\n" +
            "  <p class=\"sub\"><strong>{clientName}</strong> is requesting permission to:</p>\n" +
            "  {errorBlock}\n" +
            "  <ul class=\"scopes\">\n" +
            "    {scopeList}\n" +
            "  </ul>\n" +
            "  <p class=\"who\">You are signed in as <strong>{userSubject}</strong>.</p>\n" +
            "  <form method=\"POST\" action=\"authorize\">\n" +
            "    <input type=\"hidden\" name=\"stage\" value=\"consent\">\n" +
            "    <input type=\"hidden\" name=\"flow\" value=\"{flowId}\">\n" +
            "    <button type=\"submit\" name=\"decision\" value=\"allow\" class=\"allow\">Allow</button>\n" +
            "    <button type=\"submit\" name=\"decision\" value=\"deny\" class=\"deny\">Deny</button>\n" +
            "  </form>\n" +
            "</body>\n" +
            "</html>\n";
}
