/*
 * Author: Blake McBride
 * Date: 12/29/26
 */

package org.kissweb;

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.jar.Manifest;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.kissweb.BuildUtils.*;

/**
 * Used by the build of an application that has Kiss as <code>libs/Kiss.jar</code> rather than as source.
 * Unpacks the files in the jar that must be on disk, and keeps them in step with the jar.
 * <br><br>
 * What was unpacked is recorded in {@link #MANIFEST}: the hash of the jar, then the hash and path
 * of each file.  Only files recorded there are ever replaced or removed.
 */
class KissJar {

    static final String JAR = KissTasks.LIBS + "/Kiss.jar";

    private static final String MANIFEST = "src/main/.kiss-manifest";
    private static final String STAGED = KissTasks.BUILDDIR + "/kiss.sha";   // hash of the jar work/exploded was built with
    private static final String ROOT = "META-INF/kiss/";
    private static final String FRONTEND = "src/main/frontend/";

    private KissJar() {
    }

    /**
     * Is Kiss here as source?
     */
    static boolean isSource() {
        return exists("src/main/core/org/kissweb/KissTasks.java");
    }

    /**
     * Unpack the files of the jar, if that has not been done or the jar has changed.
     *
     * @param dirs the directories of the application's Kiss front ends, none if it has none
     */
    static void unpack(String... dirs) {
        final Map<String, byte[]> wanted = files(dirs);
        final String jarHash = hash(new File(JAR));
        final Map<String, String> have = new TreeMap<>();
        final String haveJar = readManifest(have);
        final List<String> edited = new ArrayList<>();

        if (jarHash.equals(haveJar) && have.keySet().equals(wanted.keySet())) {
            for (Map.Entry<String, String> e : have.entrySet()) {
                final File f = new File(e.getKey());
                if (!f.exists())
                    write(f, wanted.get(e.getKey()));
                else if (!hash(f).equals(e.getValue()))
                    edited.add(e.getKey());
            }
            if (!edited.isEmpty()) {
                println("NOTE: these files are part of Kiss and have been changed here.  Put the changes in Kiss too;");
                println("the next version of Kiss.jar will not be accepted until they are there or undone.");
                for (String name : edited)
                    println("    " + name);
            }
            return;
        }

        //  Nothing is changed until it is known that no one's work would be lost.
        for (Map.Entry<String, String> e : have.entrySet()) {
            final File f = new File(e.getKey());
            if (f.exists()) {
                final String h = hash(f);
                if (!h.equals(e.getValue()) && !(wanted.containsKey(e.getKey()) && h.equals(sha256(wanted.get(e.getKey())))))
                    edited.add(e.getKey());
            }
        }
        for (Map.Entry<String, byte[]> e : wanted.entrySet()) {
            final File f = new File(e.getKey());
            if (!have.containsKey(e.getKey()) && f.exists() && !hash(f).equals(sha256(e.getValue())))
                edited.add(e.getKey());
        }
        if (!edited.isEmpty())
            throw new RuntimeException("Kiss.jar has changed, but these files, which it would replace, are not as Kiss left them:\n    "
                    + String.join("\n    ", edited)
                    + "\nPut any changes you want to keep in Kiss, then delete the files and run bld again.");

        for (String name : have.keySet())
            if (!wanted.containsKey(name))
                remove(name);
        final StringBuilder manifest = new StringBuilder(jarHash).append(" ").append(JAR).append("\n");
        for (Map.Entry<String, byte[]> e : wanted.entrySet()) {
            write(new File(e.getKey()), e.getValue());
            manifest.append(sha256(e.getValue())).append(" ").append(e.getKey()).append("\n");
        }
        write(new File(MANIFEST), manifest.toString().getBytes(StandardCharsets.UTF_8));
        println("unpacked Kiss " + version());
    }

    /**
     * Remove the files that were unpacked, except any that have been changed since.
     */
    static void removeUnpacked() {
        final Map<String, String> have = new TreeMap<>();
        final List<String> edited = new ArrayList<>();
        readManifest(have);
        for (Map.Entry<String, String> e : have.entrySet()) {
            final String name = e.getKey();
            final File f = new File(name);
            if (!f.exists())
                continue;
            if (hash(f).equals(e.getValue()))
                remove(name);
            else
                edited.add(name);
        }
        if (edited.isEmpty())
            rm(MANIFEST);
        else    //  The manifest is what tells that they were changed.
            println("NOTE: these files are part of Kiss but have been changed here, and were not removed:\n    "
                    + String.join("\n    ", edited));
    }

    /**
     * Remove a file, and the front-end directories that leaves empty.
     */
    private static void remove(String name) {
        rm(name);
        //  Deleting a directory that is not empty does nothing.
        for (File d = new File(name).getParentFile(); d != null && d.getPath().replace('\\', '/').startsWith(FRONTEND) && d.delete(); )
            d = d.getParentFile();
    }

    /**
     * Remove what was built with another version of the jar.  File dates cannot tell: the old classes of the
     * application may be newer than its source and still not fit the new Kiss.
     *
     * @param prefixes where the Kiss front ends are in what is built, each empty or ending with a slash
     */
    static void removeStale(String... prefixes) {
        final String jarHash = hash(new File(JAR));
        final File staged = new File(STAGED);
        try {
            if (staged.exists() && jarHash.equals(Files.readString(staged.toPath()).trim()))
                return;
        } catch (IOException e) {
            throw new RuntimeException("error reading " + STAGED, e);
        }
        rmTree(KissTasks.explodedDir);
        //  Not all of ROOT.  WEB-INF/backend can hold data made at run time, such as oauth.db.
        final String root = "tomcat/webapps/ROOT/";
        rmTree(root + "WEB-INF/lib");
        rmTree(root + "WEB-INF/classes");
        for (String prefix : prefixes) {
            rmTree(root + prefix + "kiss");
            rmTree(root + prefix + "lib");
        }
        write(staged, jarHash.getBytes(StandardCharsets.UTF_8));
    }

    /**
     * Copy a file of the jar's META-INF/kiss directory.
     */
    static void copyResource(String name, String dest) {
        try (JarFile jar = new JarFile(JAR)) {
            write(new File(dest), read(jar, jar.getJarEntry(ROOT + name)));
        } catch (IOException e) {
            throw new RuntimeException("error reading " + name + " in " + JAR, e);
        }
    }

    /**
     * The version of Kiss in the jar.
     */
    static String version() {
        try (JarFile jar = new JarFile(JAR)) {
            final Manifest m = jar.getManifest();
            final String version = m == null ? null : m.getMainAttributes().getValue("Kiss-Version");
            return version == null ? "unknown" : version + " (" + m.getMainAttributes().getValue("Kiss-Commit") + ")";
        } catch (IOException e) {
            throw new RuntimeException("error reading " + JAR, e);
        }
    }

    /**
     * Does the index.html of a front end refer to the kiss directory?
     *
     * @param dir the directory of the front end
     */
    static boolean indexUsesKiss(String dir) {
        final File index = new File(dir + "/index.html");
        return index.exists() && text(index).contains("kiss/");
    }

    /**
     * Does the SystemInfo.js of a front end say where the back end is?  One without a SystemInfo.js does that
     * in a way of its own.
     *
     * @param dir the directory of the front end
     */
    static boolean setsBackendUrl(String dir) {
        final File info = new File(dir + "/SystemInfo.js");
        return !info.exists() || Pattern.compile("(?m)^\\s*SystemInfo\\.backendUrl\\s*=").matcher(text(info)).find();
    }

    /**
     * Check the script in the index.html of a front end.  Kiss allows a browser to run only the script it was
     * built with, so with any other the page is blank when Tomcat serves it.
     *
     * @param dir the directory of the front end
     * @return what is wrong, or null
     */
    static String checkIndex(String dir) {
        final File index = new File(dir + "/index.html");
        if (!index.exists())
            return null;
        final File ini = new File("src/main/backend/application.ini");
        if (ini.exists() && Pattern.compile("(?mi)^\\s*SecurityHeaders\\s*=\\s*\"?false").matcher(text(ini)).find())
            return null;
        final List<String> mine = scripts(text(index));
        if (mine.isEmpty())
            return null;
        final String reference = KissTasks.BUILDDIR + "/kiss-index.html";
        copyResource("index.html", reference);
        if (mine.equals(scripts(text(new File(reference)))))
            return null;
        return "The script in " + index.getPath() + " is not the one this version of Kiss allows, so browsers\n"
                + "will not run it when Tomcat serves the page.  Copy the script from " + reference + ".";
    }

    /**
     * The scripts that are in the HTML itself.  Browsers see every end of line as a newline.
     */
    private static List<String> scripts(String html) {
        final List<String> found = new ArrayList<>();
        final Matcher m = Pattern.compile("(?is)<script\\s*>(.*?)</script\\s*>")
                .matcher(html.replaceAll("(?s)<!--.*?-->", "").replace("\r\n", "\n"));
        while (m.find())
            found.add(m.group(1));
        return found;
    }

    /**
     * The files that are to be on disk, by path.
     */
    private static Map<String, byte[]> files(String... dirs) {
        final Map<String, byte[]> files = new TreeMap<>();
        try (JarFile jar = new JarFile(JAR)) {
            for (JarEntry e : Collections.list(jar.entries())) {
                final String name = e.getName();
                if (e.isDirectory() || name.contains(".."))
                    continue;
                if (name.startsWith(ROOT + "frontend/")) {
                    if (dirs.length > 0) {
                        final byte[] data = read(jar, e);
                        for (String dir : dirs)
                            files.put(dir + "/" + name.substring((ROOT + "frontend/").length()), data);
                    }
                } else if (name.equals(ROOT + "KnowledgeBase.md"))
                    files.put("AI/KnowledgeBase.md", read(jar, e));
            }
        } catch (IOException e) {
            throw new RuntimeException("error reading " + JAR, e);
        }
        if (files.isEmpty())
            throw new RuntimeException(JAR + " is not one made by 'bld jar' in Kiss");
        return files;
    }

    private static byte[] read(JarFile jar, JarEntry entry) throws IOException {
        if (entry == null)
            throw new IOException("not found");
        try (InputStream in = jar.getInputStream(entry)) {
            return in.readAllBytes();
        }
    }

    /**
     * Read the manifest.
     *
     * @param files receives the hash of each file by path
     * @return the hash of the jar the files came from, or null if there is no manifest
     */
    private static String readManifest(Map<String, String> files) {
        final Path path = Paths.get(MANIFEST);
        if (!Files.exists(path))
            return null;
        String jarHash = null;
        for (String line : text(path.toFile()).split("\n")) {
            final int i = line.indexOf(' ');
            if (i < 0)
                continue;
            if (jarHash == null)
                jarHash = line.substring(0, i);
            else
                files.put(line.substring(i + 1), line.substring(0, i));
        }
        return jarHash;
    }

    private static String text(File f) {
        try {
            return Files.readString(f.toPath());
        } catch (IOException e) {
            throw new RuntimeException("error reading " + f.getPath(), e);
        }
    }

    static String hash(File f) {
        try {
            return sha256(Files.readAllBytes(f.toPath()));
        } catch (IOException e) {
            throw new RuntimeException("error reading " + f.getPath(), e);
        }
    }

    /**
     * The same as Hash.sha256Hex, which is not used because the builder would then need much more of Kiss.
     */
    private static String sha256(byte[] data) {
        try {
            return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(data));
        } catch (NoSuchAlgorithmException e) {
            throw new RuntimeException(e);
        }
    }

    private static void write(File f, byte[] data) {
        try {
            if (f.getParentFile() != null)
                f.getParentFile().mkdirs();
            Files.write(f.toPath(), data);
        } catch (IOException e) {
            throw new RuntimeException("error writing " + f.getPath(), e);
        }
    }
}
