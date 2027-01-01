package org.kissweb.database;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.File;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.*;

/**
 * Free-text primary keys ({@link ExternalFile#encodeKeysFor}), all sharing one directory, and the
 * file names of tables that do not use it, which must never change.
 */
class ExternalFileStringKeyTest {

    private static final String PICTURE = "STRING_KEY_TEST_PICTURE";
    private static final String NO_FIELD = "STRING_KEY_TEST_NO_FIELD";
    private static final String PLAIN = "STRING_KEY_TEST_PLAIN";
    private static final String LONG = "x".repeat(400);

    private static final String[] KEYS = {
            "A", "A-B", "A-B-C", "A.B", "A-picture", "A-picture.jpeg", "A/B", "A\\B", "A B", "A ", "A%2DB", "A%",
            "..", ".", "../../escape", "/etc/x", "caf\u00e9", "\u65e5\u672c", "\ud83c\udf54", "a:b*c?", "1", "10", "1-0",
            LONG, LONG + "1", LONG + "-", "-".repeat(200)
    };

    @TempDir
    Path tempDir;

    @BeforeEach
    void setUp() {
        ExternalFile.setRootSupplier(() -> tempDir.resolve("root").toString());
        ExternalFile.setDirectoryMapper((table, pk) -> table);
        ExternalFile.encodeKeysFor("String_Key_Part");
        ExternalFile.addField(PICTURE, "string_key_part", "picture");
        ExternalFile.addField(NO_FIELD, "string_key_part", null);
        ExternalFile.addField(PLAIN, "string_key_plain", "picture");
    }

    @AfterEach
    void tearDown() {
        ExternalFile.setRootSupplier(null);
        ExternalFile.setDirectoryMapper(null);
    }

    private static void saveAll() throws Exception {
        for (int i = 0; i < KEYS.length; i++) {
            ExternalFile.saveData(PICTURE, KEYS[i], "jpeg", new byte[]{(byte) i, 1});
            ExternalFile.saveData(NO_FIELD, KEYS[i], "pdf", new byte[]{(byte) i, 2});
        }
    }

    @Test
    void everyKeyHasItsOwnFilesInsideTheDirectory() throws Exception {
        saveAll();
        for (int i = 0; i < KEYS.length; i++) {
            assertArrayEquals(new byte[]{(byte) i, 1}, ExternalFile.getBinary(PICTURE, KEYS[i], "jpeg"), KEYS[i]);
            assertArrayEquals(new byte[]{(byte) i, 2}, ExternalFile.getBinary(NO_FIELD, KEYS[i], "pdf"), KEYS[i]);
            assertEquals(ExternalFile.makeExternalFilePath(PICTURE, KEYS[i], "jpeg"), ExternalFile.getExternalFilePath(PICTURE, KEYS[i]));
        }
        try (Stream<Path> files = Files.walk(tempDir)) {
            assertTrue(files.filter(Files::isRegularFile).allMatch(f -> f.getParent().equals(tempDir.resolve("root/string_key_part"))));
        }
        assertEquals(KEYS.length * 2, tempDir.resolve("root/string_key_part").toFile().list().length);
    }

    @Test
    void deletingOneKeyLeavesAllOthers() throws Exception {
        for (String deleted : KEYS) {
            saveAll();
            ExternalFile.deleteAllExternalFiles("string_key_part", deleted);
            for (String key : KEYS) {
                assertEquals(!key.equals(deleted), ExternalFile.externalFileExists(PICTURE, key), deleted + " / " + key);
                assertEquals(!key.equals(deleted), ExternalFile.anyStartsWith(PICTURE, key, "picture"), deleted + " / " + key);
                assertEquals(key.equals(deleted) ? 0 : 2, ExternalFile.getBinary(NO_FIELD, key, "pdf").length, deleted + " / " + key);
            }
        }
    }

    @Test
    void mapperReceivesTheEncodedKey() {
        ExternalFile.setDirectoryMapper((table, pk) -> table + "/" + pk);
        assertEquals(new File(tempDir.toFile(), "root/string_key_part/A%2FB/A%2FB-picture.jpeg").getPath(),
                new File(ExternalFile.makeExternalFilePath(PICTURE, "A/B", "jpeg")).getPath());
    }

    @Test
    void emptyKeyIsRefused() {
        assertThrows(IllegalArgumentException.class, () -> ExternalFile.deleteAllExternalFiles("string_key_part", ""));
        assertThrows(IllegalArgumentException.class, () -> ExternalFile.makeExternalFilePath(PICTURE, null, "jpeg"));
    }

    @Test
    void otherTablesKeepTheirFileNames() {
        for (String key : new String[]{"1234", "00001-0000001234", "Database Version", "MAIL.HOST-2"})
            assertEquals(key + "-picture.jpeg", new File(ExternalFile.makeExternalFilePath(PLAIN, key, "jpeg")).getName());
    }

    @Test
    void integerKeysAreNotChangedByEncoding() {
        assertEquals("1234-picture.jpeg", new File(ExternalFile.makeExternalFilePath(PICTURE, "1234", "jpeg")).getName());
    }
}
