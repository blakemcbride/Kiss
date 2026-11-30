package org.kissweb.database;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.EnumSet;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.*;

/** libpq password-file rules, run against temp files through the PgPassFile test seam. */
class PgPassFileTest {

    private File dir;

    @BeforeEach
    void setUp() throws Exception {
        dir = Files.createTempDirectory("pgpasstest").toFile();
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

    private Path file(String content, Set<PosixFilePermission> perms) throws Exception {
        final File f = new File(dir, "pgpass");
        Files.deleteIfExists(f.toPath());
        Files.write(f.toPath(), content.getBytes(StandardCharsets.UTF_8));
        Files.setPosixFilePermissions(f.toPath(), perms);
        return f.toPath();
    }

    private Path file(String content) throws Exception {
        return file(content, EnumSet.of(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE));
    }

    @Test
    void exactMatch() throws Exception {
        final Path p = file("db1:5432:app:alice:pw1\n");
        assertEquals("pw1", PgPassFile.lookup(p, "db1", 5432, "app", "alice"));
        assertNull(PgPassFile.lookup(p, "db2", 5432, "app", "alice"));
        assertNull(PgPassFile.lookup(p, "db1", 5433, "app", "alice"));
        assertNull(PgPassFile.lookup(p, "db1", 5432, "other", "alice"));
        assertNull(PgPassFile.lookup(p, "db1", 5432, "app", "bob"));
        assertNull(PgPassFile.lookup(p, "DB1", 5432, "app", "alice"), "case sensitive");
    }

    @Test
    void wildcards() throws Exception {
        final Path p = file("*:*:*:alice:pw1\nhost:*:db:*:pw2\n");
        assertEquals("pw1", PgPassFile.lookup(p, "anything", 1, "anydb", "alice"));
        assertEquals("pw2", PgPassFile.lookup(p, "host", 7, "db", "bob"));
        assertNull(PgPassFile.lookup(p, "host", 7, "other", "bob"));
    }

    @Test
    void escapedColonAndBackslash() throws Exception {
        final Path p = file("h:5432:d:a\\:b\\\\c:p\\:w\\\\x\n");
        assertEquals("p:w\\x", PgPassFile.lookup(p, "h", 5432, "d", "a:b\\c"));
        assertNull(PgPassFile.lookup(p, "h", 5432, "d", "a"));
    }

    @Test
    void escapedStarIsLiteral() throws Exception {
        final Path p = file("h:5432:d:\\*:pw\n");
        assertNull(PgPassFile.lookup(p, "h", 5432, "d", "alice"));
        assertEquals("pw", PgPassFile.lookup(p, "h", 5432, "d", "*"));
    }

    @Test
    void passwordIsTheRestOfTheLine() throws Exception {
        assertEquals("a:b:c", PgPassFile.lookup(file("h:5432:d:u:a:b:c\n"), "h", 5432, "d", "u"));
    }

    @Test
    void commentsBlankAndMalformedLinesAreSkipped() throws Exception {
        final Path p = file("# h:5432:d:u:commented\n\n   \nh:5432:d\nh:5432:d:u:real\n");
        assertEquals("real", PgPassFile.lookup(p, "h", 5432, "d", "u"));
    }

    @Test
    void firstMatchWins() throws Exception {
        final Path p = file("*:*:*:*:general\nh:5432:d:u:specific\n");
        assertEquals("general", PgPassFile.lookup(p, "h", 5432, "d", "u"));
    }

    @Test
    void portDefaultsTo5432() throws Exception {
        final Path p = file("h:5432:d:u:pw\n");
        assertEquals("pw", PgPassFile.lookup(p, "h", -1, "d", "u"));
    }

    @Test
    void noMatchOrMissingFile() throws Exception {
        assertNull(PgPassFile.lookup(file(""), "h", 5432, "d", "u"));
        assertNull(PgPassFile.lookup(new File(dir, "missing").toPath(), "h", 5432, "d", "u"));
        assertNull(PgPassFile.lookup(dir.toPath(), "h", 5432, "d", "u"));
    }

    @Test
    void looseGroupOrOtherPermissionsAreIgnored() throws Exception {
        final String line = "h:5432:d:u:pw\n";
        assertNull(PgPassFile.lookup(file(line, EnumSet.of(PosixFilePermission.OWNER_READ, PosixFilePermission.GROUP_READ)), "h", 5432, "d", "u"));
        assertNull(PgPassFile.lookup(file(line, EnumSet.of(PosixFilePermission.OWNER_READ, PosixFilePermission.OTHERS_READ)), "h", 5432, "d", "u"));
        assertEquals("pw", PgPassFile.lookup(file(line, EnumSet.of(PosixFilePermission.OWNER_READ)), "h", 5432, "d", "u"));
    }

    @Test
    void overrideSeamIsUsedByLocate() throws Exception {
        final Path p = file("h:5432:d:u:viaSeam\n");
        PgPassFile.fileOverride = p;
        assertEquals(p, PgPassFile.locate());
        assertEquals("viaSeam", PgPassFile.entries().get(0).password);
    }
}
