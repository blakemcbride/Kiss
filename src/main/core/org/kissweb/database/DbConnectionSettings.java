package org.kissweb.database;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.List;

/**
 * The one place that turns the {@code Database*} settings of application.ini into the connection settings the
 * system actually uses.  {@code MainServlet} goes through {@link #resolve}.
 * <p>
 * For a PostgreSQL connection, anything application.ini does not state (host, port, database, user) is taken
 * from the PostgreSQL password file ({@link PgPassFile}, normally {@code ~/.pgpass}); the password file is never
 * read for any other database type, for which the settings are returned exactly as stated.  Elements
 * application.ini states are never overridden.
 * <ul>
 * <li>Known elements are those application.ini states; a blank or absent one is unknown (no default is applied
 *     before matching).</li>
 * <li>Candidate lines are those consistent with every known element (the field equals it exactly, or is
 *     {@code *}).</li>
 * <li>All four elements known: the first candidate wins (libpq's rule).  Otherwise: if the candidates all
 *     supply the same value (a literal, or nothing for {@code *}) for every unknown element, the first
 *     candidate wins; else the unique candidate with the most literal fields wins; else the choice is
 *     ambiguous, one WARN is logged and nothing is taken from the file.</li>
 * <li>Unknown elements are filled from the chosen line's literal fields (a {@code *} supplies nothing); then
 *     host {@code localhost} and port 5432 default; a still-missing database or user is an error.</li>
 * <li>The password is the first non-blank of: the chosen password-file line, the {@code DatabasePassword} of
 *     application.ini.  The file wins because application.ini may ship inside a WAR that every update replaces,
 *     so a server whose application-server user has a matching entry connects with that entry's password
 *     instead of the application.ini one.  A blank password is allowed.</li>
 * </ul>
 * An incomplete result logs one ERROR naming the missing elements and the sources consulted, then throws
 * {@link IncompleteException}, which {@code MainServlet} treats like any other failed database configuration.
 */
public final class DbConnectionSettings {

    private static final Logger logger = LogManager.getLogger(DbConnectionSettings.class);

    /** Where one connection element came from. */
    public enum Source {
        /** application.ini. */
        CONFIG("application.ini"),
        /** The PostgreSQL password file. */
        PGPASS("the PostgreSQL password file"),
        /** A built-in default (host localhost, port 5432). */
        DEFAULT("the built-in default"),
        /** Not supplied by anything. */
        NONE("none");

        /** A short human-readable name of the source, for messages. */
        public final String description;

        Source(String description) {
            this.description = description;
        }
    }

    /** Thrown when the database settings are incomplete; the message names what is missing and what was consulted. */
    public static final class IncompleteException extends SQLException {
        IncompleteException(String message) {
            super(message);
        }
    }

    /** The database type exactly as stated in application.ini. */
    public final String type;
    /** Null only for a non-PostgreSQL type that states none. */
    public final String host;
    /** Null only for a non-PostgreSQL type that states none. */
    public final Integer port;
    /** The database name. */
    public final String database;
    /** Null only for a non-PostgreSQL type that states none. */
    public final String user;
    /** As stated when it did not come from the password file (so possibly null for a non-PostgreSQL type). */
    public final String password;
    /** Where the host came from. */
    public final Source hostSource;
    /** Where the port came from. */
    public final Source portSource;
    /** Where the database name came from. */
    public final Source databaseSource;
    /** Where the user came from. */
    public final Source userSource;
    /** Where the password came from. */
    public final Source passwordSource;

    private DbConnectionSettings(String type, String host, Integer port, String database, String user, String password,
                                 Source hostSource, Source portSource, Source databaseSource, Source userSource,
                                 Source passwordSource) {
        this.type = type;
        this.host = host;
        this.port = port;
        this.database = database;
        this.user = user;
        this.password = password;
        this.hostSource = hostSource;
        this.portSource = portSource;
        this.databaseSource = databaseSource;
        this.userSource = userSource;
        this.passwordSource = passwordSource;
    }

    /**
     * The user to put in a connection string: URL-encoded when it came from the password file (which may hold
     * characters a JDBC URL cannot), otherwise exactly as stated.
     *
     * @return the user for a connection string
     */
    public String urlUser() {
        return userSource == Source.PGPASS ? encode(user) : user;
    }

    /**
     * The password to put in a connection string: URL-encoded when it came from the password file, otherwise
     * exactly as stated.
     *
     * @return the password for a connection string
     */
    public String urlPassword() {
        return passwordSource == Source.PGPASS ? encode(password) : password;
    }

    private static String encode(String s) {
        return URLEncoder.encode(s, StandardCharsets.UTF_8);
    }

    /**
     * One line saying where each element came from (never the values of secrets).
     *
     * @return the description
     */
    public String describeSources() {
        return "host " + hostSource.description + ", port " + portSource.description
                + ", database " + databaseSource.description + ", user " + userSource.description
                + ", password " + passwordSource.description;
    }

    /**
     * Resolves the connection settings from the values application.ini states (each may be null or blank when absent).
     *
     * @param type     the DatabaseType value; PostgreSQL is recognised case-insensitively
     * @param host     the DatabaseHost value
     * @param port     the DatabasePort value (text)
     * @param database the DatabaseName value
     * @param user     the DatabaseUser value
     * @param password the DatabasePassword value
     * @return the settings to connect with
     * @throws IncompleteException when a PostgreSQL database or user is missing or the port is not a number (after logging one ERROR)
     */
    public static DbConnectionSettings resolve(String type, String host, String port, String database, String user, String password)
            throws IncompleteException {
        if (type == null || !type.trim().equalsIgnoreCase("postgresql"))
            return other(type, host, port, database, user, password);

        final String[] known = {blankToNull(host), blankToNull(port), blankToNull(database), blankToNull(user)};
        final String iniPw = blankToNull(password) == null ? null : password;
        final Selection sel = select(PgPassFile.entries(), known);
        final PgPassFile.Entry chosen = sel.entry;
        final boolean ambiguous = sel.ambiguous;
        if (ambiguous)
            logger.warn("The PostgreSQL password file has several lines that fit the connection settings of application.ini and none is a clear best match; the file is not used");

        String h = known[PgPassFile.HOST];
        String portText = known[PgPassFile.PORT];
        String db = known[PgPassFile.DATABASE];
        String u = known[PgPassFile.USER];
        Source hostSource = Source.CONFIG;
        Source portSource = Source.CONFIG;
        Source databaseSource = Source.CONFIG;
        Source userSource = Source.CONFIG;
        if (chosen != null) {
            if (h == null && !chosen.wild[PgPassFile.HOST]) {
                h = chosen.value[PgPassFile.HOST];
                hostSource = Source.PGPASS;
            }
            if (portText == null && !chosen.wild[PgPassFile.PORT]) {
                portText = chosen.value[PgPassFile.PORT];
                portSource = Source.PGPASS;
            }
            if (db == null && !chosen.wild[PgPassFile.DATABASE]) {
                db = chosen.value[PgPassFile.DATABASE];
                databaseSource = Source.PGPASS;
            }
            if (u == null && !chosen.wild[PgPassFile.USER]) {
                u = chosen.value[PgPassFile.USER];
                userSource = Source.PGPASS;
            }
        }
        if (h == null) {
            h = "localhost";
            hostSource = Source.DEFAULT;
        }
        if (portText == null) {
            portText = "5432";
            portSource = Source.DEFAULT;
        }

        final List<String> missing = new ArrayList<>();
        if (db == null)
            missing.add("database");
        if (u == null)
            missing.add("user");
        int p = 5432;
        try {
            p = Integer.parseInt(portText.trim());
        } catch (NumberFormatException e) {
            missing.add("port (\"" + portText + "\" is not a number)");
        }
        if (!missing.isEmpty()) {
            final Path pgFile = PgPassFile.locate();
            final String msg = "Database connection settings are incomplete: missing " + String.join(", ", missing)
                    + ". Sources consulted: application.ini (DatabaseHost, DatabasePort, DatabaseName, DatabaseUser), "
                    + "the PostgreSQL password file (" + (pgFile == null ? "no location could be determined" : pgFile.toString())
                    + (ambiguous ? "; it has several lines that fit and none is a clear best match" : "; no line fits, or the file is missing, unreadable or has loose permissions")
                    + ").";
            logger.error(msg);
            throw new IncompleteException(msg);
        }

        final boolean fileHasPw = chosen != null && !chosen.password.trim().isEmpty();
        final String pw;
        final Source pwSource;
        if (fileHasPw) {
            pw = chosen.password;
            pwSource = Source.PGPASS;
        } else if (iniPw != null) {
            pw = iniPw;
            pwSource = Source.CONFIG;
        } else {
            pw = password;   // blank, or absent, exactly as stated
            pwSource = Source.NONE;
        }
        return new DbConnectionSettings(type, h, p, db, u, pw, hostSource, portSource, databaseSource, userSource, pwSource);
    }

    /** Anything that is not PostgreSQL: the settings exactly as stated.  The password file is not consulted. */
    private static DbConnectionSettings other(String type, String host, String port, String database, String user, String password) {
        final String ptxt = blankToNull(port);
        return new DbConnectionSettings(type, host, ptxt == null ? null : Integer.valueOf(ptxt), database, user, password,
                Source.CONFIG, Source.CONFIG, Source.CONFIG, Source.CONFIG, Source.CONFIG);
    }

    private static String blankToNull(String s) {
        return s == null || s.trim().isEmpty() ? null : s.trim();
    }

    /** The outcome of choosing a password-file line. */
    static final class Selection {
        final PgPassFile.Entry entry;
        final boolean ambiguous;

        Selection(PgPassFile.Entry entry, boolean ambiguous) {
            this.entry = entry;
            this.ambiguous = ambiguous;
        }
    }

    /**
     * Chooses the password-file line for the known elements ({@code known[i]} null = unknown; indexes are the
     * {@link PgPassFile} field constants).  See the class comment for the rule.
     */
    static Selection select(List<PgPassFile.Entry> entries, String[] known) {
        final List<PgPassFile.Entry> candidates = new ArrayList<>();
        for (PgPassFile.Entry e : entries) {
            boolean ok = true;
            for (int f = 0; f < 4 && ok; f++)
                if (known[f] != null)
                    ok = e.accepts(f, known[f]);
            if (ok)
                candidates.add(e);
        }
        if (candidates.isEmpty())
            return new Selection(null, false);
        final PgPassFile.Entry first = candidates.get(0);
        boolean allKnown = true;
        for (String k : known)
            allKnown &= k != null;
        if (allKnown)
            return new Selection(first, false);
        boolean agree = true;
        for (PgPassFile.Entry e : candidates)
            for (int f = 0; f < 4 && agree; f++)
                if (known[f] == null && !supplied(e, f).equals(supplied(first, f)))
                    agree = false;
        if (agree)
            return new Selection(first, false);
        int best = -1;
        PgPassFile.Entry bestEntry = null;
        boolean tie = false;
        for (PgPassFile.Entry e : candidates) {
            final int n = e.literalCount();
            if (n > best) {
                best = n;
                bestEntry = e;
                tie = false;
            } else if (n == best)
                tie = true;
        }
        return tie ? new Selection(null, true) : new Selection(bestEntry, false);
    }

    /** What a line supplies for a field: its literal value, or a marker for a wildcard. */
    private static String supplied(PgPassFile.Entry e, int field) {
        return e.wild[field] ? "\u0000*" : e.value[field];
    }
}
