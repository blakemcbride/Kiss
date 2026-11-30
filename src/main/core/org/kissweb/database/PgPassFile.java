package org.kissweb.database;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.attribute.PosixFilePermission;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Reads the PostgreSQL password file the way libpq does.
 * <p>
 * Location: the {@code PGPASSFILE} environment variable, else {@code ~/.pgpass} (the JVM user's home) on Unix,
 * {@code %APPDATA%\postgresql\pgpass.conf} on Windows.  Each line is
 * {@code hostname:port:database:username:password}; {@code #} starts a comment line; any of the first four
 * fields may be {@code *}; a literal {@code :} or {@code \} inside a field is written {@code \:} or {@code \\}.
 * Matching is exact and case-sensitive.  On a POSIX filesystem a file readable by group or others is ignored
 * (one WARN naming the file per JVM), as libpq does.  A missing or unreadable file is a silent no-match.
 * Passwords are never logged.
 * <p>
 * {@link DbConnectionSettings} is the reader that chooses a line; this class only locates and parses the file.
 */
public final class PgPassFile {

    private static final Logger logger = LogManager.getLogger(PgPassFile.class);
    /** Files already warned about for loose permissions, so each is reported once per JVM. */
    private static final Set<String> warnedFiles = ConcurrentHashMap.newKeySet();

    /** Test seam: when non-null, used instead of the PGPASSFILE / home-directory resolution. */
    static volatile Path fileOverride;

    private PgPassFile() {
    }

    /**
     * Returns the password-file location for this JVM, or null when none can be determined.
     *
     * @return the file location or null
     */
    public static Path locate() {
        final Path o = fileOverride;
        if (o != null)
            return o;
        try {
            final String env = System.getenv("PGPASSFILE");
            if (env != null && !env.trim().isEmpty())
                return Paths.get(env.trim());
            if (System.getProperty("os.name", "").toLowerCase().startsWith("windows")) {
                final String appData = System.getenv("APPDATA");
                return appData == null || appData.isEmpty() ? null : Paths.get(appData, "postgresql", "pgpass.conf");
            }
            final String home = System.getProperty("user.home");
            return home == null || home.isEmpty() ? null : Paths.get(home, ".pgpass");
        } catch (Exception e) {
            return null;
        }
    }

    /** Index of the host field of {@link Entry}. */
    static final int HOST = 0;
    /** Index of the port field of {@link Entry}. */
    static final int PORT = 1;
    /** Index of the database field of {@link Entry}. */
    static final int DATABASE = 2;
    /** Index of the user field of {@link Entry}. */
    static final int USER = 3;

    /** One usable line of the password file. */
    static final class Entry {
        /** The unescaped host, port, database and user fields (see the index constants). */
        final String[] value = new String[4];
        /** True where the field was an unescaped single {@code *}. */
        final boolean[] wild = new boolean[4];
        final String password;

        Entry(String password) {
            this.password = password;
        }

        /** True when the field matches {@code known}: it is a wildcard or equals it exactly. */
        boolean accepts(int field, String known) {
            return wild[field] || value[field].equals(known);
        }

        /** The number of non-wildcard fields. */
        int literalCount() {
            int n = 0;
            for (boolean w : wild)
                if (!w)
                    n++;
            return n;
        }
    }

    /** Reads the entries of the located file, in file order.  Never throws; empty when there is nothing usable. */
    static List<Entry> entries() {
        final Path file = locate();
        return file == null ? new ArrayList<>() : entries(file);
    }

    /**
     * Reads the entries of {@code file}, in file order.  Comment, blank and malformed lines are skipped.
     * A missing or unreadable file, or one with group or other permissions on a POSIX filesystem (one WARN),
     * yields an empty list.  Never throws.
     */
    static List<Entry> entries(Path file) {
        final List<Entry> out = new ArrayList<>();
        try {
            if (!Files.isRegularFile(file))
                return out;
            if (!permissionsAcceptable(file)) {
                if (warnedFiles.add(file.toAbsolutePath().toString()))
                    logger.warn("Ignoring password file " + file + " because its permissions allow group or other access; use chmod 0600");
                return out;
            }
            for (String line : Files.readAllLines(file, StandardCharsets.UTF_8)) {
                final Entry e = parseLine(line);
                if (e != null)
                    out.add(e);
            }
        } catch (Exception e) {
            logger.debug("Could not read password file " + file + ": " + e);
            out.clear();
        }
        return out;
    }

    /** Looks the password up in {@code file} when all four keys are known: the first matching line wins.  Null when none. */
    static String lookup(Path file, String host, int port, String database, String user) {
        if (host == null || database == null || user == null)
            return null;
        final String portText = Integer.toString(port > 0 ? port : 5432);
        final String[] known = {host, portText, database, user};
        for (Entry e : entries(file)) {
            boolean ok = true;
            for (int f = 0; f < 4 && ok; f++)
                ok = e.accepts(f, known[f]);
            if (ok)
                return e.password;
        }
        return null;
    }

    private static boolean permissionsAcceptable(Path file) throws IOException {
        final Set<PosixFilePermission> perms;
        try {
            perms = Files.getPosixFilePermissions(file);
        } catch (UnsupportedOperationException e) {
            return true;
        }
        for (PosixFilePermission p : perms)
            switch (p) {
                case GROUP_READ:
                case GROUP_WRITE:
                case GROUP_EXECUTE:
                case OTHERS_READ:
                case OTHERS_WRITE:
                case OTHERS_EXECUTE:
                    return false;
                default:
                    break;
            }
        return true;
    }

    /** Parses one line; null for a comment, a blank line or a line with fewer than five fields. */
    private static Entry parseLine(String line) {
        if (line.isEmpty() || line.charAt(0) == '#' || line.trim().isEmpty())
            return null;
        final String[] values = new String[4];
        final boolean[] wild = new boolean[4];
        final StringBuilder field = new StringBuilder();
        int fields = 0;
        boolean sawEscape = false;
        int i = 0;
        final int n = line.length();
        while (i < n && fields < 4) {
            final char c = line.charAt(i);
            if (c == '\\' && i + 1 < n) {
                field.append(line.charAt(i + 1));
                sawEscape = true;
                i += 2;
            } else if (c == ':') {
                values[fields] = field.toString();
                wild[fields] = !sawEscape && field.length() == 1 && field.charAt(0) == '*';
                fields++;
                field.setLength(0);
                sawEscape = false;
                i++;
            } else {
                field.append(c);
                i++;
            }
        }
        if (fields < 4)
            return null;
        final StringBuilder pw = new StringBuilder();
        while (i < n) {
            final char c = line.charAt(i);
            if (c == '\\' && i + 1 < n) {
                pw.append(line.charAt(i + 1));
                i += 2;
            } else {
                pw.append(c);
                i++;
            }
        }
        final Entry e = new Entry(pw.toString());
        System.arraycopy(values, 0, e.value, 0, 4);
        System.arraycopy(wild, 0, e.wild, 0, 4);
        return e;
    }
}
