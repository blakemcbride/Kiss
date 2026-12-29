package org.kissweb;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import static org.junit.jupiter.api.Assertions.*;

class RemoveDeletedTest {

    @TempDir
    Path dir;

    private void write(String name, String text) throws Exception {
        Files.createDirectories(dir.resolve(name).getParent());
        Files.writeString(dir.resolve(name), text);
    }

    private List<String> sync() {
        final Map<String, String> files = new TreeMap<>();
        KissBuildUtils.listFiles(files, dir + "/src", "", "data/");
        return KissBuildUtils.removeDeleted(dir + "/dest", dir + "/list", files);
    }

    private boolean inDest(String name) {
        return Files.exists(dir.resolve("dest/" + name));
    }

    private void put(String name) throws Exception {
        write("src/" + name, name);
        write("dest/" + name, name);
    }

    @Test
    void removesOnlyWhatTheBuildPutThere() throws Exception {
        put("keep.txt");
        put("a b/gone.txt");
        put("data/gone.txt");
        put("data/changed.txt");
        write("dest/data/made-at-run-time.db", "x");
        assertTrue(sync().isEmpty());

        for (String name : new String[]{"a b/gone.txt", "data/gone.txt", "data/changed.txt"})
            Files.delete(dir.resolve("src/" + name));
        write("dest/data/changed.txt", "changed at run time");
        assertEquals(List.of("a b/gone.txt", "data/changed.txt", "data/gone.txt"), sync());

        assertTrue(inDest("keep.txt"));
        assertFalse(inDest("a b"));
        assertFalse(inDest("data/gone.txt"));
        assertTrue(inDest("data/changed.txt"));
        assertTrue(inDest("data/made-at-run-time.db"));
        assertTrue(sync().isEmpty());
    }

    @Test
    void removesNothingWithoutAList() throws Exception {
        write("src/a.txt", "a");
        write("dest/unknown.txt", "x");
        assertTrue(sync().isEmpty());
        assertTrue(inDest("unknown.txt"));
    }
}
