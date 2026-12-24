package org.kissweb.oauth.as;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.kissweb.database.Connection;
import org.kissweb.database.Record;

import java.io.IOException;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Persistent store of {@link RegisteredClient}s, backed by the
 * {@code oauth_clients} table in the OAuth SQLite database.  The full
 * client set is read into memory on construction and thereafter
 * maintained as a cache that mirrors the on-disk state; mutations
 * update the cache and execute a single {@code INSERT}/{@code DELETE}
 * against the database.
 * <br><br>
 * The in-memory cache is retained because the client set is small
 * (typically a handful of entries) and is read on every token
 * validation --- pulling it out of memory keeps that hot path
 * allocation-free.
 * <br><br>
 * Clients registered through {@link #register} belong to the
 * application and are kept until it removes them.  Clients that register
 * themselves are removed if they never complete a sign-in.
 */
public final class ClientStore {

    private static final Logger logger = LogManager.getLogger(ClientStore.class);

    private static volatile ClientStore instance;

    private final OAuthSqliteStore               store;
    private final Map<String, RegisteredClient>  byId = new LinkedHashMap<>();
    /** Ids of clients removed by the application, whose tokens are no longer honored. */
    private final Set<String>                    removed = new HashSet<>();

    private ClientStore(OAuthSqliteStore store) {
        this.store = store;
        loadAll();
    }

    /**
     * Get the singleton instance.
     * @return the singleton, loading from the OAuth SQLite database on first call
     */
    public static ClientStore get() {
        ClientStore local = instance;
        if (local == null) {
            synchronized (ClientStore.class) {
                local = instance;
                if (local == null) {
                    local = new ClientStore(OAuthSqliteStore.get());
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
     * Persist a newly-registered client.
     *
     * @param client the client to register
     * @throws IOException if writing to the database fails
     */
    public synchronized void register(RegisteredClient client) throws IOException {
        insert(client, false);
    }

    /**
     * Persist a client that registered itself, unless the cap is reached.
     *
     * @param client    the client
     * @param maxTotal  refuse at this many clients; 0 or less means no cap
     * @param unusedTtl lifetime of registrations never used, to make room
     * @return false if the cap is reached
     * @throws IOException if writing to the database fails
     */
    synchronized boolean registerDynamic(RegisteredClient client, int maxTotal, int unusedTtl) throws IOException {
        if (maxTotal > 0 && byId.size() >= maxTotal) {
            expireUnused(unusedTtl);
            if (byId.size() >= maxTotal)
                return false;
        }
        insert(client, true);
        return true;
    }

    private void insert(RegisteredClient client, boolean dynamic) throws IOException {
        synchronized (store) {
            final Connection db = store.connection();
            try {
                final Record r = db.newRecord("oauth_clients");
                r.set("client_id",           client.getClientId());
                r.set("client_secret_hash",  client.getClientSecretHash());
                r.set("client_name",         orEmpty(client.getClientName()));
                r.set("redirect_uris",       joinSpaces(client.getRedirectUris()));
                r.set("allowed_scopes",      joinSpaces(client.getAllowedScopes()));
                r.set("allowed_grant_types", joinSpaces(client.getAllowedGrantTypes()));
                r.set("created_at",          client.getCreatedAtEpochSeconds());
                r.set("dynamic",             dynamic ? 1 : 0);
                r.addRecord();
                db.execute("DELETE FROM oauth_removed_clients WHERE client_id = ?", client.getClientId());
                db.commit();
            } catch (SQLException e) {
                rollbackQuietly(db);
                throw new IOException("Failed to register OAuth client " + client.getClientId(), e);
            }
            byId.put(client.getClientId(), client);
            removed.remove(client.getClientId());
        }
        logger.info("Registered OAuth client " + client.getClientId() + " (" + client.getClientName() + ")");
    }

    /**
     * Look up a client by id.
     *
     * @param clientId the client identifier
     * @return the client, or null if no such client is registered
     */
    public synchronized RegisteredClient get(String clientId) {
        return clientId == null ? null : byId.get(clientId);
    }

    /**
     * Remove a client from the registry and delete its refresh tokens.
     * Access tokens already issued to it are refused by a resource server
     * running with this authorization server; other resource servers accept
     * them until they expire.
     *
     * @param clientId the client to remove
     * @throws IOException if writing to the database fails
     */
    public synchronized void remove(String clientId) throws IOException {
        if (clientId == null || !byId.containsKey(clientId))
            return;
        synchronized (store) {
            final Connection db = store.connection();
            try {
                db.execute("DELETE FROM oauth_refresh_tokens WHERE client_id = ?", clientId);
                db.execute("DELETE FROM oauth_clients WHERE client_id = ?", clientId);
                db.execute("INSERT OR REPLACE INTO oauth_removed_clients (client_id, removed_at) VALUES (?, ?)",
                        clientId, System.currentTimeMillis() / 1000L);
                db.commit();
            } catch (SQLException e) {
                rollbackQuietly(db);
                throw new IOException("Failed to remove OAuth client " + clientId, e);
            }
            byId.remove(clientId);
            removed.add(clientId);
        }
        logger.info("Unregistered OAuth client " + clientId);
    }

    /** Whether the application removed this client. */
    synchronized boolean isRemoved(String clientId) {
        return removed.contains(clientId);
    }

    /**
     * Record that a sign-in was completed for a client, which keeps it.
     *
     * @param clientId the client
     * @throws IOException if writing to the database fails
     */
    synchronized void markUsed(String clientId) throws IOException {
        synchronized (store) {
            final Connection db = store.connection();
            try {
                db.execute("UPDATE oauth_clients SET last_used_at = ? WHERE client_id = ? AND last_used_at IS NULL",
                        System.currentTimeMillis() / 1000L, clientId);
                db.commit();
            } catch (SQLException e) {
                rollbackQuietly(db);
                throw new IOException("Failed to record use of OAuth client " + clientId, e);
            }
        }
    }

    /**
     * Remove self-registered clients that never completed a sign-in and are
     * older than the given lifetime.  Never removes a client registered by
     * the application, one from before usage was recorded, or one holding a
     * live refresh token.
     *
     * @param ttlSeconds the lifetime; 0 or less removes nothing
     * @return the number removed
     * @throws IOException if writing to the database fails
     */
    synchronized int expireUnused(int ttlSeconds) throws IOException {
        if (ttlSeconds <= 0)
            return 0;
        final long now = System.currentTimeMillis() / 1000L;
        synchronized (store) {
            final Connection db = store.connection();
            try {
                final List<Record> rows = db.fetchAll(
                        "SELECT client_id FROM oauth_clients WHERE dynamic = 1 AND last_used_at IS NULL " +
                        "AND created_at <= ? AND client_id NOT IN " +
                        "(SELECT client_id FROM oauth_refresh_tokens WHERE expires_at > ?)",
                        now - ttlSeconds, now);
                if (rows.isEmpty())
                    return 0;
                final List<String> ids = new ArrayList<>(rows.size());
                for (Record r : rows)
                    ids.add(r.getString("client_id"));
                for (String id : ids)
                    db.execute("DELETE FROM oauth_clients WHERE client_id = ?", id);
                db.commit();
                ids.forEach(byId::remove);
                logger.info("Removed " + ids.size() + " client registration(s) that were never used");
                return ids.size();
            } catch (Exception e) {
                rollbackQuietly(db);
                throw new IOException("Failed to expire unused OAuth clients", e);
            }
        }
    }

    /**
     * Snapshot the current set of registered clients.
     *
     * @return an immutable copy of all currently-registered clients
     */
    public synchronized Collection<RegisteredClient> all() {
        return Collections.unmodifiableList(new ArrayList<>(byId.values()));
    }

    // ------------------------------------------------------------------

    private void loadAll() {
        synchronized (store) {
            final Connection db = store.connection();
            try {
                final List<Record> rows = db.fetchAll(
                        "SELECT client_id, client_secret_hash, client_name, redirect_uris, " +
                        "allowed_scopes, allowed_grant_types, created_at " +
                        "FROM oauth_clients ORDER BY created_at");
                for (Record r : rows) {
                    final RegisteredClient c = fromRow(r);
                    if (c != null)
                        byId.put(c.getClientId(), c);
                }
                // Kept well past the life of any access token.
                db.execute("DELETE FROM oauth_removed_clients WHERE removed_at < ?",
                        System.currentTimeMillis() / 1000L - Math.max(30L * 24 * 3600,
                                AuthorizationServerConfig.get().getAccessTokenTtlSeconds()));
                db.commit();
                for (Record r : db.fetchAll("SELECT client_id FROM oauth_removed_clients"))
                    removed.add(r.getString("client_id"));
            } catch (Exception e) {
                throw new IllegalStateException("Failed to load OAuth clients from SQLite", e);
            }
        }
        if (!byId.isEmpty())
            logger.info("Loaded " + byId.size() + " OAuth client(s) from " + store.getDbPath());
    }

    private static RegisteredClient fromRow(Record r) {
        try {
            final String clientId   = r.getString("client_id");
            final String secretHash = r.getString("client_secret_hash");
            final String name       = orEmpty(r.getString("client_name"));
            final List<String> uris = splitSpaces(r.getString("redirect_uris"));
            final Set<String> scopes = new LinkedHashSet<>(splitSpaces(r.getString("allowed_scopes")));
            final Set<String> grants = new LinkedHashSet<>(splitSpaces(r.getString("allowed_grant_types")));
            final Long created      = r.getLong("created_at");
            final long createdAt    = created == null ? 0L : created;
            return new RegisteredClient(clientId,
                    (secretHash == null || secretHash.isEmpty()) ? null : secretHash,
                    name, uris, scopes, grants, createdAt);
        } catch (Exception e) {
            logger.warn("Skipping unreadable client row: " + e.getMessage());
            return null;
        }
    }

    private static void rollbackQuietly(Connection db) {
        try {
            db.rollback();
        } catch (SQLException ignored) {
        }
    }

    private static List<String> splitSpaces(String s) {
        if (s == null || s.isEmpty())
            return Collections.emptyList();
        final String[] parts = s.trim().split("\\s+");
        final List<String> out = new ArrayList<>(parts.length);
        out.addAll(Arrays.asList(parts));
        return out;
    }

    private static String joinSpaces(Collection<String> items) {
        if (items == null || items.isEmpty())
            return "";
        return String.join(" ", items);
    }

    private static String orEmpty(String s) {
        return s == null ? "" : s;
    }
}
