package org.kissweb.database;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.attribute.PosixFilePermission;
import java.util.EnumSet;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.*;
import static org.kissweb.database.DbConnectionSettings.Source.*;

/**
 * Which connection elements come from application.ini and which from the PostgreSQL password file.
 * The password-file password wins over a non-blank DatabasePassword.
 */
class DbConnectionSettingsTest {

    private File dir;

    @BeforeEach
    void setUp() throws Exception {
        dir = Files.createTempDirectory("dbconntest").toFile();
        PgPassFile.fileOverride = new File(dir, "pgpass").toPath();
    }

    @AfterEach
    void tearDown() {
        PgPassFile.fileOverride = null;
        final File[] fs = dir.listFiles();
        if (fs != null)
            for (File f : fs)
                f.delete();
        dir.delete();
    }

    private void pgpass(String content) throws Exception {
        pgpass(content, EnumSet.of(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE));
    }

    private void pgpass(String content, Set<PosixFilePermission> perms) throws Exception {
        final File f = new File(dir, "pgpass");
        Files.deleteIfExists(f.toPath());
        Files.write(f.toPath(), content.getBytes(StandardCharsets.UTF_8));
        Files.setPosixFilePermissions(f.toPath(), perms);
    }

    private static DbConnectionSettings r(String host, String port, String db, String user, String pw) throws Exception {
        return DbConnectionSettings.resolve("PostgreSQL", host, port, db, user, pw);
    }

    /** Runs the call, which must throw the incomplete-settings error; returns the first missing element named. */
    private static String missing(String host, String port, String db, String user, String pw) {
        try {
            r(host, port, db, user, pw);
        } catch (DbConnectionSettings.IncompleteException e) {
            final String m = e.getMessage();
            return m.substring(m.indexOf("missing ") + 8).split("[,.]")[0];
        } catch (Exception e) {
            fail(e);
        }
        fail("expected an incomplete-settings error");
        return null;
    }

    @Test
    void allKnownFirstMatchingLineSuppliesThePassword() throws Exception {
        pgpass("h:5432:d:u:first\n*:*:*:*:second\n");
        final DbConnectionSettings s = r("h", "5432", "d", "u", "ini");
        assertEquals("first", s.password);
        assertEquals(PGPASS, s.passwordSource);
        assertEquals(CONFIG, s.hostSource);
    }

    @Test
    void filePasswordBeatsAppIniPassword() throws Exception {
        pgpass("h:5432:d:u:fromfile\n");
        assertEquals("fromfile", r("h", "5432", "d", "u", "ini").password);
    }

    @Test
    void appIniPasswordUsedWhenTheFileSuppliesNone() throws Exception {
        assertEquals("ini", r("h", "5432", "d", "u", "ini").password);
        assertEquals(CONFIG, r("h", "5432", "d", "u", "ini").passwordSource);
        pgpass("h:5432:d:u:\n");   // matching line with an empty password
        assertEquals("ini", r("h", "5432", "d", "u", "ini").password);
        pgpass("other:5432:d:u:x\n");
        assertEquals("ini", r("h", "5432", "d", "u", "ini").password);
    }

    @Test
    void blankPasswordWithEverythingElsePresentIsAllowed() throws Exception {
        final DbConnectionSettings s = r("h", "5432", "d", "u", "");
        assertEquals("", s.password);
        assertEquals(NONE, s.passwordSource);
    }

    @Test
    void completeIniWithNoMatchingLineIsUnchanged() throws Exception {
        final DbConnectionSettings s = r("localhost", null, "app", "postgres", "postgres");
        assertEquals("postgres", s.password);
        assertEquals(5432, s.port);
        assertEquals(DEFAULT, s.portSource);
        assertEquals("localhost", s.host);
        assertEquals("postgres", s.urlPassword());
    }

    @Test
    void oneUnknownElementIsTakenFromTheFile() throws Exception {
        pgpass("localhost:5433:app:u:pw\n");
        final DbConnectionSettings s = r("localhost", null, "app", "u", "ini");
        assertEquals(5433, s.port);
        assertEquals(PGPASS, s.portSource);
        assertEquals("pw", s.password);
    }

    @Test
    void severalUnknownElements() throws Exception {
        pgpass("dbhost:5440:thedb:alice:pw\n");
        final DbConnectionSettings s = r(null, "", null, null, null);
        assertEquals("dbhost", s.host);
        assertEquals(5440, s.port);
        assertEquals("thedb", s.database);
        assertEquals("alice", s.user);
        assertEquals("pw", s.password);
        assertEquals(PGPASS, s.userSource);
    }

    @Test
    void candidatesThatAgreeUseTheFirst() throws Exception {
        pgpass("h:*:d:alice:p1\nh:*:d:alice:p2\n");
        final DbConnectionSettings s = r("h", "5432", "d", null, "x");
        assertEquals("alice", s.user);
        assertEquals("p1", s.password);
    }

    @Test
    void disagreeingCandidatesUseTheUniqueMostSpecific() throws Exception {
        pgpass("*:*:d:alice:wide\nh:5432:d:alice:specific\n");
        final DbConnectionSettings s = r("h", null, "d", null, "x");
        assertEquals("alice", s.user);
        assertEquals("specific", s.password);
        assertEquals(5432, s.port);
        assertEquals(PGPASS, s.portSource);
    }

    @Test
    void starAndLiteralCountAsDifferent() throws Exception {
        pgpass("h:*:d:alice:p1\nh:5433:d:alice:p2\n");
        final DbConnectionSettings s = r("h", null, "d", "alice", "x");
        //  most literal fields wins: the second line
        assertEquals(5433, s.port);
        assertEquals("p2", s.password);
    }

    @Test
    void ambiguousCandidatesFallBackToAppIniAlone() throws Exception {
        pgpass("h:5432:d:u:p1\nh:5433:d:u:p2\n");
        final DbConnectionSettings s = r("h", null, "d", "u", "ini");
        assertEquals(DEFAULT, s.portSource);
        assertEquals(5432, s.port);
        assertEquals("ini", s.password);
    }

    @Test
    void ambiguousUserIsAnError() throws Exception {
        pgpass("h:*:d:alice:p1\nh:*:d:bob:p2\n");
        assertEquals("user", missing("h", "5432", "d", null, "ini"));
    }

    @Test
    void aWildcardCannotSupplyAnElementButSuppliesThePassword() throws Exception {
        pgpass("*:*:*:*:pw\n");
        assertEquals("user", missing("h", "5432", "d", null, "ini"));
        final DbConnectionSettings s = r(null, null, "d", "u", "ini");
        assertEquals("pw", s.password);
        assertEquals("localhost", s.host);
        assertEquals(DEFAULT, s.hostSource);
    }

    @Test
    void missingDatabaseOrUserIsAnError() throws Exception {
        assertEquals("database", missing("h", "5432", null, "u", "x"));
        assertEquals("user", missing("h", "5432", "d", "", "x"));
        assertEquals("database", missing(null, null, null, null, null));
    }

    @Test
    void badPortIsAnError() {
        assertTrue(missing("h", "abc", "d", "u", "x").startsWith("port"));
    }

    @Test
    void aLooselyPermittedFileSuppliesNothing() throws Exception {
        pgpass("h:5432:d:alice:pw\n", EnumSet.of(PosixFilePermission.OWNER_READ, PosixFilePermission.GROUP_READ));
        assertEquals("user", missing("h", "5432", "d", null, "x"));
        assertEquals("x", r("h", "5432", "d", "alice", "x").password);
    }

    @Test
    void nonPostgresIsNeverTouched() throws Exception {
        pgpass("*:*:*:*:frompg\n");
        for (String type : new String[]{"SQLite", "MySQL", "mssql", "Oracle", null, ""}) {
            final DbConnectionSettings s = DbConnectionSettings.resolve(type, null, null, "x", "", "cfg");
            assertEquals("cfg", s.password);
            assertEquals("", s.user);
            assertNull(s.host);
            assertNull(s.port);
            assertEquals("cfg", s.urlPassword());
        }
    }

    @Test
    void passwordFromTheFileIsUrlEncodedForTheConnectionString() throws Exception {
        pgpass("h:5432:d:u:a&b c\n");
        final DbConnectionSettings s = r("h", "5432", "d", "u", "");
        assertEquals("a&b c", s.password);
        assertEquals("a%26b+c", s.urlPassword());
    }
}
