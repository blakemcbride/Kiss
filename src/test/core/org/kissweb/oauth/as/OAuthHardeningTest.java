package org.kissweb.oauth.as;

import jakarta.servlet.http.Cookie;
import jakarta.servlet.http.HttpServletRequest;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestInstance;
import org.kissweb.database.Connection;
import org.kissweb.database.Record;
import org.kissweb.json.JSONArray;
import org.kissweb.json.JSONObject;
import org.kissweb.restServer.MainServlet;

import java.io.File;
import java.io.IOException;
import java.nio.file.FileSystems;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.junit.jupiter.api.Assertions.*;

/** Attack cases against the authorization server's servlets and stores. */
@TestInstance(TestInstance.Lifecycle.PER_CLASS)
class OAuthHardeningTest {

    private static final String CALLBACK = "https://claude.ai/api/mcp/auth_callback";
    private static final String ALLOW_LIST = "https://chatgpt.com/connector/oauth/* " + CALLBACK;
    private static final String VERIFIER = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk";

    private Path tempDir;
    private AuthorizationServlet authorize;

    @BeforeAll
    void setupOnce() throws Exception {
        tempDir = Files.createTempDirectory("kiss-oauth-hard-");
        MainServlet.setApplicationPath(tempDir + "/");
        authorize = new AuthorizationServlet();
        authorize.init(FakeHttp.servletConfig());
    }

    @AfterAll
    void teardownOnce() {
        for (File f : tempDir.toFile().listFiles())
            f.delete();
        tempDir.toFile().delete();
    }

    @BeforeEach
    void freshState() {
        resetSingletons();
        new File(tempDir.toFile(), "oauth.db").delete();
        for (String key : new String[]{"OAuthAsIniFile", "OAuthAuthorizationServer", "OAuthRedirectUriAllowList",
                "OAuthSessionTtlSeconds", "OAuthRegistrationLimitPerHour", "OAuthSecondFactorMaxAttempts",
                "OAuthSecondFactorCodeTtlSeconds", "OAuthAccessTokenTtlSeconds", "OAuthRefreshTokenTtlSeconds",
                "OAuthMaxPendingSignIns", "OAuthMaxPendingSignInsPerAddress", "OAuthMaxRegisteredClients",
                "OAuthUnusedClientTtlSeconds", "OAuthPruneIntervalSeconds"})
            MainServlet.putEnvironment(key, "");
        MainServlet.putEnvironment("OAuthAsEnabled", "true");
        MainServlet.putEnvironment("OAuthAsIssuer", "https://as.example");
        MainServlet.putEnvironment("OAuthAsSqliteFile", "oauth.db");
        AsExtensions.setUserAuthenticator((u, p) -> "amy".equals(u) && "pw".equals(p) ? new AuthenticatedUser("user-amy") : null);
        AsExtensions.setSecondFactorProvider(null);
        DynamicClientRegistrationServlet.resetRateLimit();
        AuthorizationServlet.resetPending();
        AuthorizationCodeStore.get().clear();
    }

    @AfterEach
    void cleanup() {
        AsExtensions.setSecondFactorProvider(null);
        AsExtensions.setUserAuthenticator(null);
    }

    private static void resetSingletons() {
        AuthorizationServerConfig.reset();
        KeyManager.reset();
        ClientStore.reset();
        RefreshTokenStore.reset();
        OAuthSqliteStore.reset();
    }

    private static void set(String key, String value) {
        MainServlet.putEnvironment(key, value);
        AuthorizationServerConfig.reset();
    }

    // ==================================================================
    // K1: browser binding
    // ==================================================================

    @Test
    void flow_cannotBeFinishedFromAnotherBrowser() throws Exception {
        client("c1", CALLBACK);
        final Flow flow = start("c1", CALLBACK, "");

        // No cookie at all.
        FakeHttp.Response r = post(flow, null, "stage", "login", "username", "amy", "password", "pw");
        assertEquals(400, r.status);
        assertNull(r.cookie("oauth_session"));

        // Another browser's cookie value under the right name.
        r = post(flow, new Cookie(flow.cookie.getName(), "x".repeat(43)), "stage", "login", "username", "amy", "password", "pw");
        assertEquals(400, r.status);

        // The attacker's browser is not able to approve after the fact either.
        assertEquals(200, post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "pw").status);
        r = post(flow, null, "stage", "consent", "decision", "allow");
        assertEquals(400, r.status);
        assertNull(r.redirect);

        r = post(flow, flow.cookie, "stage", "consent", "decision", "allow");
        assertEquals(302, r.status);
        assertTrue(r.redirect.startsWith(CALLBACK + "?code="));
        assertEquals(0, r.cookie("oauth_flow_").getMaxAge(), "flow cookie removed");

        // And the flow is spent.
        assertNull(post(flow, flow.cookie, "stage", "consent", "decision", "allow").redirect);
    }

    @Test
    void flowCookie_attributes_contextPath_andConcurrentFlows() throws Exception {
        client("c1", CALLBACK);
        final FakeHttp.Request get = authorizeRequest("c1", CALLBACK, "");
        get.contextPath = "/app";
        get.secure = true;
        final Flow first = run(get);
        assertEquals("/app/oauth/", first.cookie.getPath());
        assertTrue(first.cookie.isHttpOnly());
        assertTrue(first.cookie.getSecure());
        assertEquals("Lax", first.cookie.getAttribute("SameSite"));
        assertTrue(first.response.body().contains("action=\"authorize\""), "relative URL works under a context path");

        final Flow second = start("c1", CALLBACK, "");
        assertNotEquals(first.cookie.getName(), second.cookie.getName());

        // One browser holding both cookies completes both.
        for (Flow f : List.of(second, first)) {
            final FakeHttp.Request login = postRequest(f, "stage", "login", "username", "amy", "password", "pw");
            login.contextPath = "/app";
            login.cookies.add(first.cookie);
            login.cookies.add(second.cookie);
            final FakeHttp.Response r = send(login);
            assertEquals(200, r.status);
            assertEquals("/app/oauth/", r.cookie("oauth_session").getPath());
            assertEquals(302, post(f, f.cookie, "stage", "consent", "decision", "allow").status);
        }
    }

    // ==================================================================
    // K2: no redirect before client and redirect_uri are validated
    // ==================================================================

    @Test
    void badResponseType_doesNotRedirectToUnvalidatedUri() throws Exception {
        client("c1", CALLBACK);
        for (String[] c : new String[][]{{"c1", "https://evil.example/"}, {"nobody", "https://evil.example/"},
                {null, "https://evil.example/"}}) {
            final FakeHttp.Request get = authorizeRequest(c[0], c[1], "").param("response_type", "token");
            final FakeHttp.Response r = get(get);
            assertEquals(400, r.status);
            assertNull(r.redirect);
        }
        // With a registered URI the error still goes back to the client.
        final FakeHttp.Response r = get(authorizeRequest("c1", CALLBACK, "").param("response_type", "token"));
        assertTrue(r.redirect.startsWith(CALLBACK + "?error=unsupported_response_type"));
    }

    // ==================================================================
    // K3
    // ==================================================================

    @Test
    void authenticator_canSeeTheRequest_andOldFormStillWorks() throws Exception {
        client("c1", CALLBACK);
        final List<String> seen = new ArrayList<>();
        AsExtensions.setUserAuthenticator(new UserAuthenticator() {
            @Override
            public AuthenticatedUser authenticate(String u, String p) {
                return null;
            }

            @Override
            public AuthenticatedUser authenticate(String u, String p, HttpServletRequest request) {
                seen.add(request.getRemoteAddr());
                return new AuthenticatedUser("user-amy");
            }
        });
        final Flow flow = start("c1", CALLBACK, "");
        assertTrue(post(flow, flow.cookie, "stage", "login", "username", "a", "password", "b").body().contains("Allow"));
        assertEquals(List.of("192.0.2.1"), seen);
    }

    // ==================================================================
    // K4: hashed refresh tokens, migration, atomic rotation
    // ==================================================================

    @Test
    void refreshTokens_areNotStoredInClearText_andFileIsOwnerOnly() throws Exception {
        RefreshTokenStore.get().store(token("rt-secret-value", "fam", "c1"));
        RefreshTokenStore.get().rotate("rt-secret-value", token("rt-successor-value", "fam", "c1"));
        for (Record r : OAuthSqliteStore.get().connection().fetchAll("SELECT jti, rotated_to_jti FROM oauth_refresh_tokens")) {
            assertTrue(r.getString("jti").startsWith("sha256:"));
            final String rotated = r.getString("rotated_to_jti");
            assertTrue(rotated == null || rotated.startsWith("sha256:"));
        }
        assertEquals("rt-secret-value", RefreshTokenStore.get().get("rt-secret-value").getJti());
        assertNull(RefreshTokenStore.get().get(RefreshTokenStore.hash("rt-successor-value")), "a stored hash is not a token");
        final File db = tempDir.resolve("oauth.db").toFile();
        assertFalse(new String(Files.readAllBytes(db.toPath()), "ISO-8859-1").contains("rt-secret-value"));
        if (FileSystems.getDefault().supportedFileAttributeViews().contains("posix"))
            assertEquals("rw-------", PosixFilePermissions.toString(Files.getPosixFilePermissions(db.toPath())));
    }

    @Test
    void oldDatabase_isMigratedOnce_tokensKeepWorking_andReuseIsDetected() throws Exception {
        client("c1", CALLBACK);
        // Recreate what earlier versions wrote: clear-text values.
        final Connection db = OAuthSqliteStore.get().connection();
        insertClearText(db, "old-rotated", "fam-used", "old-successor");
        insertClearText(db, "old-successor", "fam-used", null);
        insertClearText(db, "old-live", "fam-live", "");
        db.execute("UPDATE oauth_meta SET meta_value = ? WHERE meta_key = ?", "1", "schema_version");
        db.commit();
        resetSingletons();

        final RefreshTokenStore store = RefreshTokenStore.get();
        assertEquals("2", OAuthSqliteStore.get().connection()
                .fetchOne("SELECT meta_value FROM oauth_meta WHERE meta_key = ?", "schema_version").getString("meta_value"));
        assertEquals(RefreshTokenStore.hash("old-successor"), store.get("old-rotated").getRotatedToJti());
        assertFalse(store.get("old-live").isRotated());
        assertFalse(new String(Files.readAllBytes(tempDir.resolve("oauth.db")), "ISO-8859-1").contains("old-live"));
        assertEquals(0, RefreshTokenStore.hashStoredTokens(OAuthSqliteStore.get().connection()), "nothing left to convert");

        client("after-migration", CALLBACK);        // writes still work
        assertEquals(200, refresh("c1", "old-live").status, "a live token is still accepted");
        assertEquals(400, refresh("c1", "old-rotated").status);
        assertNull(store.get("old-successor"), "family revoked on reuse");
    }

    @Test
    void refreshToken_concurrentUse_succeedsOnlyOnce() throws Exception {
        client("c1", CALLBACK);
        KeyManager.get();
        for (int round = 0; round < 10; round++) {
            final String value = "rt-" + round;
            RefreshTokenStore.get().store(token(value, "fam-" + round, "c1"));
            final int threads = 8;
            final ExecutorService pool = Executors.newFixedThreadPool(threads);
            final CountDownLatch go = new CountDownLatch(1);
            final List<Future<Integer>> results = new ArrayList<>();
            for (int i = 0; i < threads; i++)
                results.add(pool.submit(() -> {
                    go.await();
                    return refresh("c1", value).status;
                }));
            go.countDown();
            int ok = 0;
            for (Future<Integer> f : results)
                if (f.get(30, TimeUnit.SECONDS) == 200)
                    ok++;
            pool.shutdown();
            assertEquals(1, ok);
        }
    }

    @Test
    void rotate_refusesAnAlreadyRotatedToken() throws Exception {
        final RefreshTokenStore store = RefreshTokenStore.get();
        store.store(token("a", "fam", "c1"));
        store.rotate("a", token("b", "fam", "c1"));
        assertThrows(RefreshTokenStore.AlreadyRotatedException.class, () -> store.rotate("a", token("c", "fam", "c1")));
        assertNull(store.get("c"));
    }

    // ==================================================================
    // K7
    // ==================================================================

    @Test
    void sessionReuse_skipsPassword_unlessTtlIsZero() throws Exception {
        client("c1", CALLBACK);
        Flow flow = start("c1", CALLBACK, "");
        Cookie session = post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "pw").cookie("oauth_session");
        FakeHttp.Request again = authorizeRequest("c1", CALLBACK, "");
        again.cookies.add(session);
        assertTrue(get(again).body().contains("value=\"consent\""));

        set("OAuthSessionTtlSeconds", "0");
        again = authorizeRequest("c1", CALLBACK, "");
        again.cookies.add(session);   // a cookie from before the change
        assertTrue(get(again).body().contains("name=\"password\""));
        flow = start("c1", CALLBACK, "");
        final FakeHttp.Response r = post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "pw");
        assertTrue(r.body().contains("value=\"consent\""));
        assertNull(r.cookie("oauth_session"));
    }

    // ==================================================================
    // K8
    // ==================================================================

    @Test
    void registration_refusesDangerousUris_withoutAnyList() throws Exception {
        for (String bad : new String[]{"javascript:alert(1)", "JavaScript:alert(1)", "data:text/html,x", "/relative", "//host/x",
                "http://example.com/cb", "http://127.0.0.1.evil.com/cb", "https://user@example.com/cb",
                "https://a@b@example.com/", "https:/nohost", "https://example.com/a b", "https://example.com/cb#f",
                "file:///etc/passwd", "not a uri"})
            assertEquals(400, register(bad).status, bad);
        for (String good : new String[]{"https://example.com/cb", "http://localhost:5000/cb", "http://127.0.0.1/cb",
                "http://[::1]:9/cb", "com.example.app:/cb", "cursor://anysphere.cursor-mcp/oauth/callback"})
            assertEquals(201, register(good).status, good);
    }

    @Test
    void registration_allowList_rejectsLookAlikesAndPathTricks() throws Exception {
        set("OAuthRedirectUriAllowList", ALLOW_LIST);
        assertEquals(201, register(CALLBACK).status);
        assertEquals(201, register("https://chatgpt.com/connector/oauth/abc_123-XY").status);
        assertEquals(201, register("https://CHATGPT.com:443/connector/oauth/abc").status);
        for (String bad : new String[]{
                "https://chatgpt.com.evil.com/connector/oauth/abc", "https://chatgpt.com./connector/oauth/abc",
                "https://evilchatgpt.com/connector/oauth/abc", "https://chatgpt.com@evil.com/connector/oauth/abc",
                "https://evil.com/https://chatgpt.com/connector/oauth/abc", "https://evil.com/?u=" + CALLBACK,
                "https://chatgpt.com:8443/connector/oauth/abc", "https://chatgpt.com/connector/oauth/",
                "https://chatgpt.com/connector/oauth", "https://chatgpt.com/connector/oauthx/abc",
                "https://chatgpt.com/connector/oauth/../../evil", "https://chatgpt.com/connector/oauth/./x",
                "https://chatgpt.com/connector/oauth/%2e%2e/evil", "https://chatgpt.com/connector/oauth/a%2fb",
                "https://chatgpt.com/connector/oauth/..;/evil", "https://chatgpt.com/connector/oauth//evil",
                "https://chatgpt.com/connector/oauth/a\\..\\b", "https://chatgpt.com/connector/oauth/a?next=x",
                "https://chatgpt.com\\@evil.com/connector/oauth/a", CALLBACK + "/x", CALLBACK + "?x=1",
                "http://localhost:5000/cb", "com.example.app:/cb"})
            assertEquals(400, register(bad).status, bad);
        // One bad URI spoils the registration.
        assertEquals(400, register(CALLBACK, "https://evil.example/cb").status);
    }

    @Test
    void allowList_isEnforcedAgainAtAuthorize() throws Exception {
        client("early", "https://evil.example/cb");
        client("good", CALLBACK);
        assertEquals(200, get(authorizeRequest("early", "https://evil.example/cb", "")).status);
        set("OAuthRedirectUriAllowList", ALLOW_LIST);
        for (String type : new String[]{"code", "token"}) {
            final FakeHttp.Response r = get(authorizeRequest("early", "https://evil.example/cb", "").param("response_type", type));
            assertEquals(400, r.status);
            assertNull(r.redirect);
        }
        assertEquals(200, get(authorizeRequest("good", CALLBACK, "")).status);
        // A list with no usable entry permits nothing.
        set("OAuthRedirectUriAllowList", "garbage");
        assertEquals(400, get(authorizeRequest("good", CALLBACK, "")).status);
    }

    @Test
    void registration_isBounded_andRateLimited() throws Exception {
        final String[] many = new String[11];
        for (int i = 0; i < many.length; i++)
            many[i] = "https://example.com/" + i;
        assertEquals(400, register(many).status);
        assertEquals(400, register("https://example.com/" + "a".repeat(2000)).status);

        FakeHttp.Request big = new FakeHttp.Request();
        big.body = "{\"x\":\"" + "a".repeat(20000) + "\"}";
        assertEquals(413, registerRaw(big).status);
        big = new FakeHttp.Request();
        big.body = "{\"redirect_uris\":[\"https://example.com/cb\"],\"client_name\":\"" + "n".repeat(300) + "\"}";
        assertEquals(400, registerRaw(big).status);

        set("OAuthRegistrationLimitPerHour", "3");
        DynamicClientRegistrationServlet.resetRateLimit();
        for (int i = 0; i < 3; i++)
            assertEquals(201, register("https://example.com/cb").status);
        final FakeHttp.Request forged = registration("https://example.com/cb");
        forged.headers.put("X-Forwarded-For", "203.0.113.9");
        assertEquals(429, registerRaw(forged).status, "a forged header does not get a new allowance");
        final FakeHttp.Request other = registration("https://example.com/cb");
        other.remoteAddr = "192.0.2.2";
        assertEquals(201, registerRaw(other).status);
    }

    // ==================================================================
    // K9
    // ==================================================================

    private static final class Mailer implements SecondFactorProvider {
        final LinkedBlockingQueue<String> sent = new LinkedBlockingQueue<>();
        final List<String> rejected = new ArrayList<>();
        boolean conceal = true;

        @Override
        public void deliverCode(AuthenticatedUser user, String code, String remoteAddress) {
            sent.add(code);
        }

        @Override
        public boolean concealPasswordResult() {
            return conceal;
        }

        @Override
        public void codeRejected(AuthenticatedUser user, String remoteAddress) {
            rejected.add(user.getSubject());
        }

        String code() throws InterruptedException {
            final String c = sent.poll(10, TimeUnit.SECONDS);
            assertNotNull(c, "no code delivered");
            return c;
        }
    }

    private Mailer secondFactor() throws IOException {
        client("c1", CALLBACK);
        final Mailer mailer = new Mailer();
        AsExtensions.setSecondFactorProvider(mailer);
        return mailer;
    }

    private static String wrong(String code) {
        return code.equals("000000") ? "000001" : "000000";
    }

    @Test
    void codeStep_mustPassBeforeConsent() throws Exception {
        final Mailer mailer = secondFactor();
        final Flow flow = start("c1", CALLBACK, "");

        // Nothing to skip to before the password step.
        assertEquals(400, post(flow, flow.cookie, "stage", "code", "code", "000000").status);

        FakeHttp.Response r = post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "pw");
        assertTrue(r.body().contains("name=\"code\""));
        assertFalse(r.body().contains("user-amy"));
        assertNull(r.cookie("oauth_session"), "no session until the code is entered");
        final String code = mailer.code();
        assertTrue(code.matches("\\d{6}"));

        r = post(flow, flow.cookie, "stage", "consent", "decision", "allow");
        assertNull(r.redirect);
        assertTrue(r.body().contains("name=\"code\""));

        r = post(flow, flow.cookie, "stage", "code", "code", wrong(code));
        assertTrue(r.body().contains("Incorrect code"));
        assertEquals(List.of("user-amy"), mailer.rejected);

        r = post(flow, flow.cookie, "stage", "code", "code", code);
        assertTrue(r.body().contains("value=\"consent\""));
        assertNotNull(r.cookie("oauth_session"));
        // Single use.
        assertEquals(400, post(flow, flow.cookie, "stage", "code", "code", code).status);
        assertNotNull(post(flow, flow.cookie, "stage", "consent", "decision", "allow").redirect);
    }

    @Test
    void codeStep_wrongPasswordLooksTheSame() throws Exception {
        final Mailer mailer = secondFactor();
        final Flow good = start("c1", CALLBACK, "");
        final Flow bad = start("c1", CALLBACK, "");
        final FakeHttp.Response g = post(good, good.cookie, "stage", "login", "username", "amy", "password", "pw");
        final FakeHttp.Response b = post(bad, bad.cookie, "stage", "login", "username", "amy", "password", "no");
        mailer.code();
        assertEquals(g.status, b.status);
        assertEquals(g.body().replace(good.id, "F"), b.body().replace(bad.id, "F"));
        assertEquals(g.cookies.size(), b.cookies.size());
        for (int i = 0; i < 6; i++) {
            final FakeHttp.Response gr = post(good, good.cookie, "stage", "code", "code", "abc");
            final FakeHttp.Response br = post(bad, bad.cookie, "stage", "code", "code", "abc");
            assertEquals(gr.status, br.status);
            assertEquals(gr.body().replace(good.id, "F"), br.body().replace(bad.id, "F"));
        }
        assertTrue(mailer.sent.isEmpty(), "no code for a wrong password");
    }

    @Test
    void codeStep_revealsWrongPasswordOnlyIfAsked() throws Exception {
        final Mailer mailer = secondFactor();
        mailer.conceal = false;
        final Flow flow = start("c1", CALLBACK, "");
        assertTrue(post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "no")
                .body().contains("Invalid username or password"));
    }

    @Test
    void codeStep_attemptsRunOut_andGoingBackDoesNotResetThem() throws Exception {
        final Mailer mailer = secondFactor();
        set("OAuthSecondFactorMaxAttempts", "3");
        final Flow flow = start("c1", CALLBACK, "");
        post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "pw");
        final String code = mailer.code();
        post(flow, flow.cookie, "stage", "code", "code", wrong(code));
        post(flow, flow.cookie, "stage", "code", "code", wrong(code));
        post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "pw");
        assertTrue(mailer.sent.isEmpty(), "no new code within the flow");
        // Another browser cannot use up attempts.
        post(flow, null, "stage", "code", "code", wrong(code));
        assertTrue(post(flow, flow.cookie, "stage", "code", "code", wrong(code)).body().contains("Too many"));
        final FakeHttp.Response r = post(flow, flow.cookie, "stage", "code", "code", code);
        assertEquals(400, r.status);
        assertNull(r.cookie("oauth_session"));
        assertNull(post(flow, flow.cookie, "stage", "consent", "decision", "allow").redirect);
    }

    @Test
    void codeStep_expiredCodeIsRefused() throws Exception {
        final Mailer mailer = secondFactor();
        set("OAuthSecondFactorCodeTtlSeconds", "1");
        final Flow flow = start("c1", CALLBACK, "");
        post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "pw");
        final String code = mailer.code();
        Thread.sleep(2100);
        final FakeHttp.Response r = post(flow, flow.cookie, "stage", "code", "code", code);
        assertEquals(400, r.status);
        assertTrue(r.body().contains("expired"));
        assertNull(post(flow, flow.cookie, "stage", "consent", "decision", "allow").redirect);
    }

    // ==================================================================
    // Consent page and Content-Security-Policy
    // ==================================================================

    @Test
    void consentPage_allowsTheRedirectUnderFormActionSelf() {
        final FakeHttp.Response r = new FakeHttp.Response();
        r.proxy().addHeader("Content-Security-Policy", "frame-ancestors 'none'");
        r.proxy().addHeader("Content-Security-Policy", "default-src 'self'; form-action 'self'");
        AuthorizationServlet.allowFormRedirect(r.proxy(), CALLBACK);
        assertEquals(List.of("frame-ancestors 'none'", "default-src 'self'; form-action 'self' https://claude.ai"),
                r.headers.get("Content-Security-Policy"));

        final FakeHttp.Response none = new FakeHttp.Response();
        AuthorizationServlet.allowFormRedirect(none.proxy(), CALLBACK);
        assertTrue(none.headers.isEmpty());
    }

    // ==================================================================
    // Removed and unapproved clients
    // ==================================================================

    private static String familyOf(String value) {
        final RefreshToken t = RefreshTokenStore.get().get(value);
        return t == null ? null : t.getFamilyId();
    }

    @Test
    void removingAClient_deletesItsRefreshTokens_andStopsItsAccessTokens() throws Exception {
        client("c1", CALLBACK);
        client("c2", CALLBACK);
        RefreshTokenStore.get().store(token("rt1", "f1", "c1"));
        RefreshTokenStore.get().store(token("rt2", "f2", "c2"));
        final JSONObject claims = new JSONObject();
        claims.put("iss", "https://as.example");
        claims.put("client_id", "c1");
        assertFalse(IssuedTokenCheck.isRefused(claims));

        ClientStore.get().remove("c1");
        assertNull(familyOf("rt1"));
        assertEquals("f2", familyOf("rt2"));
        assertEquals(401, refresh("c1", "rt1").status);
        assertTrue(IssuedTokenCheck.isRefused(claims));
        resetSingletons();
        assertTrue(IssuedTokenCheck.isRefused(claims), "remembered across a restart");

        // Another issuer's token is not this server's business.
        claims.put("iss", "https://other.example");
        assertFalse(IssuedTokenCheck.isRefused(claims));
        // Registering the id again restores it.
        claims.put("iss", "https://as.example");
        client("c1", CALLBACK);
        assertFalse(IssuedTokenCheck.isRefused(claims));
    }

    @Test
    void tokenOfAClientThatIsGone_isRevokedWhenPresented() throws Exception {
        RefreshTokenStore.get().store(token("orphan", "f", "gone"));
        assertEquals(401, refresh("someone-else", "orphan").status);
        assertEquals("f", familyOf("orphan"), "only the claimed owner's token");
        assertEquals(401, refresh("gone", "orphan").status);
        assertNull(familyOf("orphan"));
    }

    @Test
    void clientDroppedFromAllowList_cannotRefreshOrRedeem() throws Exception {
        client("bad", "https://evil.example/cb");
        client("good", CALLBACK);
        RefreshTokenStore.get().store(token("rt-bad", "fb", "bad"));
        RefreshTokenStore.get().store(token("rt-good", "fg", "good"));
        final long now = System.currentTimeMillis() / 1000L;
        AuthorizationCodeStore.get().store(new AuthorizationCode("code-bad", "bad", new AuthenticatedUser("user-amy"),
                "https://evil.example/cb", new LinkedHashSet<>(), null,
                PkceValidator.sha256Base64Url(VERIFIER), "S256", null, now + 60));
        set("OAuthRedirectUriAllowList", ALLOW_LIST);
        final JSONObject claims = new JSONObject();
        claims.put("iss", "https://as.example");
        claims.put("client_id", "bad");
        assertTrue(IssuedTokenCheck.isRefused(claims));

        FakeHttp.Response r = refresh("bad", "rt-bad");
        assertEquals(400, r.status);
        assertTrue(r.body().contains("invalid_grant"));
        assertNull(familyOf("rt-bad"), "family revoked");
        r = new FakeHttp.Response();
        new TokenServlet().doPost(new FakeHttp.Request().param("grant_type", "authorization_code")
                .param("client_id", "bad").param("code", "code-bad").param("redirect_uri", "https://evil.example/cb")
                .param("code_verifier", VERIFIER).proxy(), r.proxy());
        assertEquals(400, r.status);
        assertFalse(r.body().contains("access_token"));
        assertEquals(200, refresh("good", "rt-good").status);
    }

    // ==================================================================
    // Bounded sign-in records
    // ==================================================================

    private FakeHttp.Response authorizeFrom(String address) throws Exception {
        final FakeHttp.Request r = authorizeRequest("c1", CALLBACK, "");
        r.remoteAddr = address;
        return get(r);
    }

    @Test
    void floodingOneAddressOrAll_neverDisplacesASignInUnderWay() throws Exception {
        client("c1", CALLBACK);
        set("OAuthMaxPendingSignInsPerAddress", "3");
        set("OAuthMaxPendingSignIns", "5");
        final Flow victim = start("c1", CALLBACK, "");     // 192.0.2.1
        for (int i = 0; i < 3; i++)
            assertEquals(200, authorizeFrom("198.51.100.7").status);
        assertEquals(503, authorizeFrom("198.51.100.7").status);
        // A forged header does not help; another /64 address in the same prefix is the same caller.
        final FakeHttp.Request forged = authorizeRequest("c1", CALLBACK, "");
        forged.remoteAddr = "198.51.100.7";
        forged.headers.put("X-Forwarded-For", "203.0.113.5");
        assertEquals(503, get(forged).status);
        assertEquals(200, authorizeFrom("2001:db8:1:2::1").status);
        assertEquals(503, authorizeFrom("203.0.113.1").status, "global cap");

        assertEquals(200, post(victim, victim.cookie, "stage", "login", "username", "amy", "password", "pw").status);
        assertNotNull(post(victim, victim.cookie, "stage", "consent", "decision", "allow").redirect);
        assertEquals(200, authorizeFrom("203.0.113.1").status, "room again");
        assertEquals(RateLimiter.addressKey("2001:db8:1:2::1"), RateLimiter.addressKey("2001:db8:1:2:ffff::9"));
        assertNotEquals(RateLimiter.addressKey("2001:db8:1:2::1"), RateLimiter.addressKey("2001:db8:1:3::1"));
    }

    @Test
    void sessionsAndCodes_areBounded_withoutBlockingTheSignIn() throws Exception {
        client("c1", CALLBACK);
        set("OAuthMaxPendingSignInsPerAddress", "1");
        Flow flow = start("c1", CALLBACK, "");
        assertNotNull(post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "pw").cookie("oauth_session"));
        assertNotNull(post(flow, flow.cookie, "stage", "consent", "decision", "allow").redirect);
        flow = start("c1", CALLBACK, "");
        final FakeHttp.Response r = post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "pw");
        assertNull(r.cookie("oauth_session"), "at the session cap");
        assertTrue(r.body().contains("value=\"consent\""), "but signed in");
        // The first code is still unredeemed, so there is no room for another: the flow is kept.
        final FakeHttp.Response busy = post(flow, flow.cookie, "stage", "consent", "decision", "allow");
        assertNull(busy.redirect);
        assertTrue(busy.body().contains("busy"));
        AuthorizationCodeStore.get().clear();
        assertNotNull(post(flow, flow.cookie, "stage", "consent", "decision", "allow").redirect);
    }

    @Test
    void oversizedParameters_areRefused() throws Exception {
        client("c1", CALLBACK);
        for (String[] p : new String[][]{{"state", "4097"}, {"scope", "2049"}, {"nonce", "513"},
                {"resource", "2049"}, {"code_challenge", "129"}}) {
            final String big = "a".repeat(Integer.parseInt(p[1]));
            final FakeHttp.Response r = get(authorizeRequest("c1", CALLBACK, "").param(p[0], big));
            assertTrue(r.redirect.startsWith(CALLBACK + "?error=invalid_request"), p[0]);
            assertFalse(r.redirect.contains(big));
        }
        assertEquals(200, get(authorizeRequest("c1", CALLBACK, "s".repeat(4096))).status);
    }

    // ==================================================================
    // Registered clients
    // ==================================================================

    private static String registeredId() throws IOException {
        final FakeHttp.Response r = register(CALLBACK);
        assertEquals(201, r.status, r.body());
        return new JSONObject(r.body()).getString("client_id");
    }

    private static void age(String clientId) throws Exception {
        final Connection db = OAuthSqliteStore.get().connection();
        db.execute("UPDATE oauth_clients SET created_at = ? WHERE client_id = ?", 1, clientId);
        db.commit();
    }

    @Test
    void unusedRegistrationsExpire_butNothingInUse() throws Exception {
        client("static", CALLBACK);                 // registered by the application
        final String unused = registeredId();
        final String withToken = registeredId();
        final String signedIn = registeredId();
        final String fresh = registeredId();
        RefreshTokenStore.get().store(token("live", "f", withToken));
        final Flow flow = start(signedIn, CALLBACK, "");
        post(flow, flow.cookie, "stage", "login", "username", "amy", "password", "pw");
        assertNotNull(post(flow, flow.cookie, "stage", "consent", "decision", "allow").redirect);
        for (String id : new String[]{"static", unused, withToken, signedIn})
            age(id);

        assertEquals(1, ClientStore.get().expireUnused(7 * 24 * 3600));
        assertNull(ClientStore.get().get(unused));
        for (String id : new String[]{"static", withToken, signedIn, fresh})
            assertNotNull(ClientStore.get().get(id), id);
        resetSingletons();
        assertNull(ClientStore.get().get(unused));
        assertEquals(0, ClientStore.get().expireUnused(0));
    }

    @Test
    void atTheCap_newRegistrationsAreRefused_andClientsKept() throws Exception {
        set("OAuthMaxRegisteredClients", "3");
        client("static", CALLBACK);
        final String a = registeredId();
        final String b = registeredId();
        assertEquals(503, register(CALLBACK).status);
        for (String id : new String[]{"static", a, b})
            assertNotNull(ClientStore.get().get(id));
        client("static2", CALLBACK);                // the application is not capped
        // Stale unused registrations make room.
        age(a);
        age(b);
        assertEquals(201, register(CALLBACK).status);
        assertNotNull(ClientStore.get().get("static"));
    }

    @Test
    void clientsFromAnExistingDatabase_areTreatedAsInUse() throws Exception {
        // The table as earlier versions created it.
        final Connection old = new Connection(Connection.ConnectionType.SQLite,
                "jdbc:sqlite:" + tempDir.resolve("oauth.db"));
        old.executeImmediate("CREATE TABLE oauth_clients (client_id TEXT PRIMARY KEY, client_secret_hash TEXT, "
                + "client_name TEXT, redirect_uris TEXT, allowed_scopes TEXT, allowed_grant_types TEXT, "
                + "created_at INTEGER NOT NULL)");
        old.execute("INSERT INTO oauth_clients VALUES (?, ?, ?, ?, ?, ?, ?)",
                "legacy", null, "Legacy", CALLBACK, "", "authorization_code refresh_token", 1);
        old.commit();
        old.close();

        assertEquals(0, ClientStore.get().expireUnused(1));
        assertNotNull(ClientStore.get().get("legacy"));
        assertNotNull(ClientStore.get().get(registeredId()));
        resetSingletons();                          // columns are added only once
        assertNotNull(ClientStore.get().get("legacy"));
    }

    // ==================================================================
    // Helpers
    // ==================================================================

    private static final class Flow {
        String id;
        Cookie cookie;
        FakeHttp.Response response;
    }

    private static void client(String id, String redirectUri) throws IOException {
        ClientStore.get().register(new RegisteredClient(id, null, "Client " + id, List.of(redirectUri),
                new LinkedHashSet<>(), Set.of("authorization_code", "refresh_token"), 1));
    }

    private static FakeHttp.Request authorizeRequest(String clientId, String redirectUri, String state) {
        final FakeHttp.Request r = new FakeHttp.Request()
                .param("response_type", "code").param("redirect_uri", redirectUri).param("state", state)
                .param("code_challenge", PkceValidator.sha256Base64Url(VERIFIER)).param("code_challenge_method", "S256");
        if (clientId != null)
            r.param("client_id", clientId);
        return r;
    }

    private FakeHttp.Response get(FakeHttp.Request request) throws Exception {
        final FakeHttp.Response response = new FakeHttp.Response();
        authorize.doGet(request.proxy(), response.proxy());
        return response;
    }

    private Flow run(FakeHttp.Request request) throws Exception {
        final Flow flow = new Flow();
        flow.response = get(request);
        final Matcher m = Pattern.compile("name=\"flow\" value=\"([^\"]+)\"").matcher(flow.response.body());
        assertTrue(m.find(), flow.response.body());
        flow.id = m.group(1);
        flow.cookie = flow.response.cookie("oauth_flow_" + flow.id);
        assertNotNull(flow.cookie);
        return flow;
    }

    private Flow start(String clientId, String redirectUri, String state) throws Exception {
        return run(authorizeRequest(clientId, redirectUri, state));
    }

    private static FakeHttp.Request postRequest(Flow flow, String... params) {
        final FakeHttp.Request r = new FakeHttp.Request().param("flow", flow.id);
        for (int i = 0; i < params.length; i += 2)
            r.param(params[i], params[i + 1]);
        return r;
    }

    private FakeHttp.Response send(FakeHttp.Request request) throws Exception {
        final FakeHttp.Response response = new FakeHttp.Response();
        authorize.doPost(request.proxy(), response.proxy());
        return response;
    }

    private FakeHttp.Response post(Flow flow, Cookie cookie, String... params) throws Exception {
        final FakeHttp.Request r = postRequest(flow, params);
        if (cookie != null)
            r.cookies.add(cookie);
        return send(r);
    }

    private static RefreshToken token(String value, String family, String clientId) {
        final long now = System.currentTimeMillis() / 1000L;
        return new RefreshToken(value, family, clientId, "user-amy", null, new LinkedHashSet<>(), null,
                now, now + 3600, null);
    }

    private static void insertClearText(Connection db, String jti, String family, String rotatedTo) throws Exception {
        final long now = System.currentTimeMillis() / 1000L;
        db.execute("INSERT INTO oauth_refresh_tokens (jti, family_id, client_id, user_sub, user_extra_claims, scopes, "
                        + "audience, created_at, expires_at, rotated_to_jti) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
                jti, family, "c1", "user-amy", "", "", "", now, now + 3600, rotatedTo);
    }

    private static FakeHttp.Response refresh(String clientId, String value) throws IOException {
        final FakeHttp.Response response = new FakeHttp.Response();
        new TokenServlet().doPost(new FakeHttp.Request().param("grant_type", "refresh_token")
                .param("client_id", clientId).param("refresh_token", value).proxy(), response.proxy());
        return response;
    }

    private static FakeHttp.Request registration(String... uris) {
        final JSONObject body = new JSONObject();
        final JSONArray a = new JSONArray();
        for (String u : uris)
            a.put(u);
        body.put("redirect_uris", a);
        body.put("token_endpoint_auth_method", "none");
        final FakeHttp.Request r = new FakeHttp.Request();
        r.body = body.toString();
        return r;
    }

    private static FakeHttp.Response registerRaw(FakeHttp.Request request) throws IOException {
        final FakeHttp.Response response = new FakeHttp.Response();
        new DynamicClientRegistrationServlet().doPost(request.proxy(), response.proxy());
        return response;
    }

    private static FakeHttp.Response register(String... uris) throws IOException {
        return registerRaw(registration(uris));
    }
}
