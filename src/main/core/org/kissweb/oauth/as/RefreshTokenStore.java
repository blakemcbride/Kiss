package org.kissweb.oauth.as;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.kissweb.database.Connection;
import org.kissweb.database.Record;
import org.kissweb.json.JSONObject;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Base64;
import java.util.Collection;
import java.util.Collections;
import java.util.HexFormat;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;

/**
 * Persistent store of {@link RefreshToken}s with rotation and
 * stolen-token detection, backed by the {@code oauth_refresh_tokens}
 * table of the OAuth SQLite database.
 * <br><br>
 * Unlike {@link ClientStore} this class does <em>not</em> maintain an
 * in-memory cache of the whole table.  Refresh tokens churn quickly,
 * may accumulate into the thousands between prune sweeps, and are only
 * read on the token endpoint --- a SQLite point query by primary key
 * is faster than walking a HashMap of every token ever issued.
 * <br><br>
 * <h2>Stored form</h2>
 * The token value is never written to disk.  The {@code jti} and
 * {@code rotated_to_jti} columns hold {@code sha256:<hex>} of the value,
 * so a copy of the database does not yield usable tokens.
 * <br><br>
 * <h2>Rotation</h2>
 * Every successful refresh issues a brand-new refresh token (with a new
 * {@code jti}) in the same family ({@link RefreshToken#getFamilyId}) and
 * marks the old one as rotated.  The client must use the new token from
 * here on; the old one is permanently consumed.
 * <br><br>
 * <h2>Reuse detection</h2>
 * If a refresh token marked as rotated is presented again --- which
 * should never happen for an honest client, because it has already
 * upgraded to the successor --- the store treats this as evidence that
 * the rotated token has been stolen and was replayed.  The framework
 * reacts by {@link #revokeFamily revoking the entire family}, forcing
 * the legitimate user to authenticate again.  This is the OAuth 2.1
 * mechanism described in RFC 6749bis \S{}6.1.
 * <br><br>
 * <h2>Pruning</h2>
 * Refresh tokens expire (default 30 days).  Expired entries are dropped
 * by {@link #pruneExpired}, which the {@link OAuthSqliteStore#tryStartPrune}
 * gate causes the token and authorize endpoints to call periodically
 * --- no cron required.  The {@code expires_at} column is indexed so
 * the prune sweep is cheap regardless of table size.
 */
public final class RefreshTokenStore {

    private static final Logger logger = LogManager.getLogger(RefreshTokenStore.class);

    private static volatile RefreshTokenStore instance;

    private final OAuthSqliteStore store;

    private RefreshTokenStore(OAuthSqliteStore store) {
        this.store = store;
    }

    /**
     * Get the singleton instance.
     * @return the singleton, opening the OAuth SQLite database on first call
     */
    public static RefreshTokenStore get() {
        RefreshTokenStore local = instance;
        if (local == null) {
            synchronized (RefreshTokenStore.class) {
                local = instance;
                if (local == null) {
                    local = new RefreshTokenStore(OAuthSqliteStore.get());
                    instance = local;
                }
            }
        }
        return local;
    }

    /** Reset the singleton.  Intended for tests. */
    public static synchronized void reset() {
        instance = null;
    }

    /**
     * Persist a freshly-issued refresh token (called when an
     * authorization code is exchanged for the first time).
     *
     * @param token the new refresh token
     * @throws IOException if writing to the database fails
     */
    public void store(RefreshToken token) throws IOException {
        synchronized (store) {
            final Connection db = store.connection();
            try {
                insertRow(db, token);
                db.commit();
            } catch (SQLException e) {
                rollbackQuietly(db);
                throw new IOException("Failed to store refresh token", e);
            }
        }
    }

    /**
     * Look up a refresh token by its {@code jti} value (which is also
     * the secret string the client holds).
     *
     * @param jti the refresh-token value
     * @return the token, or null if no such token exists in the store.
     *         {@link RefreshToken#getJti} returns the value passed in;
     *         {@link RefreshToken#getRotatedToJti} returns the successor's
     *         hash, its value not being recoverable.
     */
    public RefreshToken get(String jti) {
        if (jti == null)
            return null;
        synchronized (store) {
            final Connection db = store.connection();
            try {
                final Record r = db.fetchOne(
                        "SELECT jti, family_id, client_id, user_sub, user_extra_claims, scopes, " +
                        "audience, created_at, expires_at, rotated_to_jti " +
                        "FROM oauth_refresh_tokens WHERE jti = ?", hash(jti));
                return r == null ? null : fromRow(r, jti);
            } catch (Exception e) {
                throw new IllegalStateException("Failed to look up refresh token", e);
            }
        }
    }

    /**
     * Consume an old refresh token and store its successor in a single
     * atomic operation.  The old token is marked as rotated with its
     * {@code rotated_to_jti} pointer set to the successor; the new
     * token is added to the same family.  Both writes occur inside one
     * SQLite transaction so the on-disk state is never observed
     * mid-rotation.
     *
     * @param oldJti    the JTI of the token being consumed
     * @param successor the freshly-minted replacement
     * @throws IOException if writing to the database fails
     * @throws AlreadyRotatedException if the old token was already consumed,
     *         as when two requests use it at the same time
     * @throws IllegalStateException if the old token is unknown
     */
    public void rotate(String oldJti, RefreshToken successor) throws IOException {
        synchronized (store) {
            final Connection db = store.connection();
            try {
                // The check and both writes happen under the store's
                // monitor, so only one caller can consume a token.
                final Record r = db.fetchOne(
                        "SELECT rotated_to_jti FROM oauth_refresh_tokens WHERE jti = ?", hash(oldJti));
                if (r == null) {
                    rollbackQuietly(db);
                    throw new IllegalStateException("Refresh token to rotate is unknown");
                }
                final String rotated = r.getString("rotated_to_jti");
                if (rotated != null && !rotated.isEmpty()) {
                    rollbackQuietly(db);
                    throw new AlreadyRotatedException();
                }
                db.execute("UPDATE oauth_refresh_tokens SET rotated_to_jti = ? WHERE jti = ?",
                        hash(successor.getJti()), hash(oldJti));
                insertRow(db, successor);
                db.commit();
            } catch (IllegalStateException e) {
                throw e;
            } catch (Exception e) {
                rollbackQuietly(db);
                throw new IOException("Failed to rotate refresh token", e);
            }
        }
    }

    /**
     * Revoke every refresh token that belongs to the given family.
     * Called when the framework detects that a rotated token has been
     * replayed (probable theft).
     *
     * @param familyId the family id (from {@link RefreshToken#getFamilyId})
     * @throws IOException if writing to the database fails
     */
    public void revokeFamily(String familyId) throws IOException {
        if (familyId == null || familyId.isEmpty())
            return;
        int removed;
        synchronized (store) {
            final Connection db = store.connection();
            try {
                removed = countByFamily(db, familyId);
                if (removed == 0)
                    return;
                db.execute("DELETE FROM oauth_refresh_tokens WHERE family_id = ?", familyId);
                db.commit();
            } catch (Exception e) {
                rollbackQuietly(db);
                throw new IOException("Failed to revoke refresh-token family " + familyId, e);
            }
        }
        logger.warn("Revoked refresh-token family " + familyId + " (" + removed + " token(s))");
    }

    /**
     * Drop expired tokens.  Called periodically when {@link OAuthSqliteStore#tryStartPrune}
     * returns true.
     *
     * @return the number of tokens removed
     * @throws IOException if writing to the database fails
     */
    public int pruneExpired() throws IOException {
        final long now = System.currentTimeMillis() / 1000L;
        int removed;
        synchronized (store) {
            final Connection db = store.connection();
            try {
                removed = countExpired(db, now);
                if (removed == 0)
                    return 0;
                db.execute("DELETE FROM oauth_refresh_tokens WHERE expires_at <= ?", now);
                db.commit();
            } catch (Exception e) {
                rollbackQuietly(db);
                throw new IOException("Failed to prune expired refresh tokens", e);
            }
        }
        if (removed > 0)
            logger.info("Pruned " + removed + " expired refresh token(s)");
        return removed;
    }

    /**
     * Snapshot the currently-stored tokens.  Intended for tests and
     * monitoring; production OAuth flows look up by JTI.
     *
     * @return an immutable copy of every token currently held; the
     *         {@code jti} values are the stored hashes, not usable tokens
     */
    public Collection<RefreshToken> all() {
        synchronized (store) {
            final Connection db = store.connection();
            try {
                final List<Record> rows = db.fetchAll(
                        "SELECT jti, family_id, client_id, user_sub, user_extra_claims, scopes, " +
                        "audience, created_at, expires_at, rotated_to_jti " +
                        "FROM oauth_refresh_tokens ORDER BY created_at");
                final List<RefreshToken> out = new ArrayList<>(rows.size());
                for (Record r : rows)
                    out.add(fromRow(r, r.getString("jti")));
                return Collections.unmodifiableList(out);
            } catch (Exception e) {
                throw new IllegalStateException("Failed to enumerate refresh tokens", e);
            }
        }
    }

    // ------------------------------------------------------------------

    private static void insertRow(Connection db, RefreshToken t) throws SQLException {
        final Record r = db.newRecord("oauth_refresh_tokens");
        r.set("jti",               hash(t.getJti()));
        r.set("family_id",         t.getFamilyId());
        r.set("client_id",         t.getClientId());
        r.set("user_sub",          t.getUserSubject());
        r.set("user_extra_claims", encodeExtras(t.getUserExtraClaims()));
        r.set("scopes",            joinSpaces(t.getScopes()));
        r.set("audience",          t.getAudience());
        r.set("created_at",        t.getCreatedAtEpochSeconds());
        r.set("expires_at",        t.getExpiresAtEpochSeconds());
        r.set("rotated_to_jti",    t.getRotatedToJti() == null ? null : hash(t.getRotatedToJti()));
        r.addRecord();
    }

    private static int countByFamily(Connection db, String familyId) throws Exception {
        return (int) db.fetchCount(
                "SELECT 1 FROM oauth_refresh_tokens WHERE family_id = ?", familyId);
    }

    private static int countExpired(Connection db, long now) throws Exception {
        return (int) db.fetchCount(
                "SELECT 1 FROM oauth_refresh_tokens WHERE expires_at <= ?", now);
    }

    private static RefreshToken fromRow(Record r, String jti) throws SQLException {
        final String familyId = r.getString("family_id");
        final String clientId = r.getString("client_id");
        final String userSub  = r.getString("user_sub");
        final JSONObject extras = decodeExtras(r.getString("user_extra_claims"));
        final Set<String> scopes = new LinkedHashSet<>(splitSpaces(r.getString("scopes")));
        final String audience = r.getString("audience");
        final Long createdL   = r.getLong("created_at");
        final Long expiresL   = r.getLong("expires_at");
        final long createdAt  = createdL == null ? 0L : createdL;
        final long expiresAt  = expiresL == null ? 0L : expiresL;
        final String rotated  = r.getString("rotated_to_jti");
        return new RefreshToken(jti, familyId, clientId, userSub, extras, scopes,
                (audience == null || audience.isEmpty()) ? null : audience,
                createdAt, expiresAt,
                (rotated == null || rotated.isEmpty()) ? null : rotated);
    }

    private static final String HASH_PREFIX = "sha256:";

    /** The stored form of a token value.  Values never contain a colon. */
    static String hash(String value) {
        try {
            final MessageDigest md = MessageDigest.getInstance("SHA-256");
            return HASH_PREFIX + HexFormat.of().formatHex(md.digest(value.getBytes(StandardCharsets.UTF_8)));
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException(e);
        }
    }

    /**
     * Replace any token values still stored in clear text with their
     * hashes, in one transaction.
     *
     * @param db the open state database
     * @return the number of rows converted
     * @throws SQLException if the conversion fails; nothing is changed
     */
    static int hashStoredTokens(Connection db) throws SQLException {
        try {
            // Overwrite the old values on disk rather than leave them in free space.
            try (java.sql.Statement s = db.getSQLConnection().createStatement()) {
                s.execute("PRAGMA secure_delete = ON");
            }
            final List<Record> rows = db.fetchAll(
                    "SELECT jti, rotated_to_jti FROM oauth_refresh_tokens " +
                    "WHERE jti NOT LIKE 'sha256:%' " +
                    "OR (rotated_to_jti <> '' AND rotated_to_jti NOT LIKE 'sha256:%')");
            for (Record r : rows) {
                final String jti = r.getString("jti");
                final String rotated = r.getString("rotated_to_jti");
                db.execute("UPDATE oauth_refresh_tokens SET jti = ?, rotated_to_jti = ? WHERE jti = ?",
                        jti.startsWith(HASH_PREFIX) ? jti : hash(jti),
                        rotated == null || rotated.isEmpty() || rotated.startsWith(HASH_PREFIX) ? rotated : hash(rotated),
                        jti);
            }
            db.execute("UPDATE oauth_meta SET meta_value = ? WHERE meta_key = ?", "2", "schema_version");
            db.commit();
            return rows.size();
        } catch (Exception e) {
            rollbackQuietly(db);
            throw new SQLException("Failed to hash stored refresh tokens", e);
        }
    }

    /** Thrown by {@link #rotate} when the token has already been consumed. */
    public static final class AlreadyRotatedException extends IllegalStateException {
        AlreadyRotatedException() {
            super("Refresh token has already been rotated");
        }
    }

    private static void rollbackQuietly(Connection db) {
        try {
            db.rollback();
        } catch (SQLException ignored) {
        }
    }

    /** Serialize extra claims as base64(UTF-8 JSON); kept symmetric with the legacy ini encoding. */
    private static String encodeExtras(JSONObject claims) {
        if (claims == null || claims.length() == 0)
            return "";
        return Base64.getEncoder().encodeToString(claims.toString().getBytes(StandardCharsets.UTF_8));
    }

    private static JSONObject decodeExtras(String s) {
        if (s == null || s.isEmpty())
            return new JSONObject();
        try {
            return new JSONObject(new String(Base64.getDecoder().decode(s), StandardCharsets.UTF_8));
        } catch (RuntimeException e) {
            return new JSONObject();
        }
    }

    private static List<String> splitSpaces(String s) {
        if (s == null || s.isEmpty())
            return Collections.emptyList();
        return Arrays.asList(s.trim().split("\\s+"));
    }

    private static String joinSpaces(Collection<String> items) {
        if (items == null || items.isEmpty())
            return "";
        return String.join(" ", items);
    }
}
