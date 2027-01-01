package org.kissweb.database;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.*;

/**
 * Rows whose keys vary in length (plain integers) sharing one directory:  the files of row 1 must
 * not be confused with those of rows 10 to 19.
 */
class ExternalFileSharedDirectoryTest {

    private static final String PICTURE = "SHARED_DIR_TEST_PICTURE";
    private static final String NO_FIELD = "SHARED_DIR_TEST_NO_FIELD";

    @TempDir
    Path tempDir;

    @BeforeEach
    void setUp() {
        ExternalFile.setRootSupplier(() -> tempDir.toString());
        ExternalFile.setDirectoryMapper((table, pk) -> table);
        ExternalFile.addField(PICTURE, "shared", "picture");
        ExternalFile.addField(NO_FIELD, "shared", null);
    }

    @AfterEach
    void tearDown() {
        ExternalFile.setRootSupplier(null);
        ExternalFile.setDirectoryMapper(null);
    }

    @Test
    void deleteLeavesLongerKeysAlone() throws Exception {
        ExternalFile.saveData(PICTURE, "1", "jpeg", new byte[]{1});
        ExternalFile.saveData(NO_FIELD, "1", "pdf", new byte[]{1});
        ExternalFile.saveData(PICTURE, "10", "jpeg", new byte[]{2});
        ExternalFile.saveData(NO_FIELD, "19", "pdf", new byte[]{3});

        ExternalFile.deleteAllExternalFiles("shared", "1");

        assertFalse(ExternalFile.externalFileExists(PICTURE, "1"));
        assertEquals(0, ExternalFile.getBinary(PICTURE, "1", "jpeg").length);
        assertEquals(0, ExternalFile.getBinary(NO_FIELD, "1", "pdf").length);
        assertArrayEquals(new byte[]{2}, ExternalFile.getBinary(PICTURE, "10", "jpeg"));
        assertArrayEquals(new byte[]{3}, ExternalFile.getBinary(NO_FIELD, "19", "pdf"));
    }

    @Test
    void existenceChecksUseTheWholeKey() throws Exception {
        ExternalFile.saveData(PICTURE, "10", "jpeg", new byte[]{2});

        assertFalse(ExternalFile.externalFileExists(PICTURE, "1"));
        assertFalse(ExternalFile.anyStartsWith(PICTURE, "1", null));
        assertTrue(ExternalFile.externalFileExists(PICTURE, "10"));
        assertTrue(ExternalFile.anyStartsWith(PICTURE, "10", null));
        assertTrue(ExternalFile.anyStartsWith(PICTURE, "10", "pic"));
    }
}
