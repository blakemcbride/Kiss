import java.io.IOException;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * The part of convert-to-jar that changes the text of files: the application's Tasks.java and index.html.
 * What belongs to the application is what is in no version of Kiss, so it is given all of them.
 * <br><br>
 * Arguments: the application, a directory with all versions of Kiss's Tasks.java, one with all versions of
 * its index.html, a directory for the results, and the directories of its Kiss front ends relative to
 * src/main/frontend, "." being that directory itself.  Run in the Kiss clone.  The application is not changed.
 */
public class Convert {

    private static final Pattern ADD = Pattern.compile("^\\w+\\.add\\((.*)\\);");
    private static final Pattern SCRIPT = Pattern.compile("(?is)<script\\s*>(.*?)</script\\s*>");
    private static final Pattern COMMENT = Pattern.compile("(?s)<!--.*?-->");

    public static void main(String[] args) throws IOException {
        final Path app = Path.of(args[0]);
        final Path out = Path.of(args[3]);
        final List<String> dirs = List.of(args).subList(4, args.length);
        tasks(read(app.resolve("src/main/precompiled/Tasks.java")), readAll(Path.of(args[1])), dirs, out);
        for (String dir : dirs)
            index(app.resolve("src/main/frontend").resolve(dir).normalize().resolve("index.html"), readAll(Path.of(args[2])),
                    out.resolve("frontend").resolve(dir).normalize());
    }

    /**
     * Make the application's new Tasks.java: the usual one, with its port, database drivers, libraries, and front ends.
     */
    private static void tasks(String old, List<String> versions, List<String> dirs, Path out) throws IOException {
        final Set<String> kissLines = new HashSet<>();
        final Set<String> kissLibraries = new HashSet<>();
        for (String version : versions)
            for (String line : version.split("\n")) {
                kissLines.add(line.trim());
                kissLibraries.add(library(line));
            }

        final StringBuilder downloaded = new StringBuilder();
        final StringBuilder local = new StringBuilder();
        final StringBuilder active = new StringBuilder();
        final List<String> comments = new ArrayList<>();
        final List<String> left = new ArrayList<>();
        String port = "8000";
        for (String raw : old.split("\n")) {
            final String line = raw.trim();
            final Matcher p = Pattern.compile("int portBase\\s*=\\s*(\\d+)").matcher(line);
            final Matcher add = ADD.matcher(line);
            if (p.find())
                port = p.group(1);
            else if (add.find()) {
                active.append(line).append("\n");
                if (!kissLibraries.contains(library(line)) || line.contains("mysql-connector")) {
                    final String converted = convert(add.group(1));
                    if (converted == null)
                        left.add(line);
                    else {
                        final StringBuilder dest = converted.contains("://") ? downloaded : local;
                        for (String c : comments)
                            dest.append("        ").append(c).append("\n");
                        dest.append("        ").append(converted).append(line.substring(add.end())).append("\n");
                        System.out.println("library kept: " + converted.replaceAll(".*[/\"]([^/\"]+)\"\\);$", "$1"));
                    }
                }
            } else if (!line.isEmpty() && !line.startsWith("//") && !line.startsWith("*") && !line.startsWith("/*") && !kissLines.contains(line))
                left.add(line);
            if (line.startsWith("//") && !kissLines.contains(line))
                comments.add(line);
            else
                comments.clear();
        }

        String text = read(Path.of("app-files/Tasks.java")).replace("portBase = 8000", "portBase = " + port);
        final String[][] drivers = {{"postgresql", "/postgresql/"}, {"sqlite", "sqlite-jdbc"}, {"sqlServer", "mssql-jdbc"}, {"oracle", "ojdbc"}};
        for (String[] driver : drivers)
            if (active.indexOf(driver[1]) < 0) {
                text = text.replace("        " + driver[0] + "(dep);\n", "");
                System.out.println("database driver not used before, so left out: " + driver[0]);
            }
        final String example = "        //  dep.add(LIBS, \"https://repo1.maven.org/maven2/org/jline/jline/3.26.3/jline-3.26.3.jar\");\n";
        if (!text.contains(example))
            throw new IllegalStateException("app-files/Tasks.java is not as expected");
        if (downloaded.length() > 0)
            text = text.replace(example, downloaded);
        if (local.length() > 0)
            text = text.substring(0, text.lastIndexOf('}'))
                    + "\n    /**\n     * The libraries this application needs that are kept in the libs directory.\n     */\n"
                    + "    @Override\n    protected void applicationLocalDependencies(LocalDependencies dep) {\n" + local + "    }\n}\n";
        final List<String> names = dirs.stream().map(d -> d.equals(".") ? "" : d).toList();
        if (!names.isEmpty() && !names.equals(List.of("")))
            text = text.substring(0, text.lastIndexOf('}'))
                    + "\n    /**\n     * Where the Kiss front ends of this application are, in src/main/frontend.\n     */\n"
                    + "    @Override\n    protected String[] frontendDirectories() {\n        return new String[]{\""
                    + String.join("\", \"", names) + "\"};\n    }\n}\n";
        Files.writeString(out.resolve("Tasks.java"), text);
        if (!left.isEmpty())
            Files.writeString(out.resolve("left"), String.join("\n", left) + "\n");
    }

    /**
     * A line that adds a library, without its version.
     */
    private static String library(String line) {
        final Matcher m = ADD.matcher(line.trim());
        return m.find() ? m.group(1).replaceAll("\\d+(\\.\\w+)+?(?=/|\\.jar|\")", "V") : "";
    }

    /**
     * The present form of a call that adds a library.
     *
     * @return null if it cannot be used as it is, because it has names defined elsewhere
     */
    private static String convert(String args) {
        final List<String> strings = new ArrayList<>();
        final Matcher m = Pattern.compile("\"([^\"]*)\"").matcher(args);
        while (m.find())
            strings.add(m.group(1));
        final String rest = args.replaceAll("\"[^\"]*\"", "").replaceAll("\\bLIBS\\b|[,\\s]", "");
        if (!rest.isEmpty() || strings.isEmpty())
            return null;
        final String last = strings.get(strings.size() - 1);
        if (!last.endsWith(".jar"))
            return null;
        if (last.contains("://")) {
            //  The older form also has the name of the file.  The present one takes it from the address.
            if (strings.size() == 2 && !last.endsWith("/" + strings.get(0)))
                return null;
            return args.contains("LIBS") ? "dep.add(LIBS, \"" + last + "\");" : null;
        }
        if (strings.size() != 1)
            return null;
        final String name = last.startsWith("libs/") ? last.substring(5) : last;
        return name.contains("/") || !args.contains("LIBS") && name.equals(last) ? null : "dep.add(LIBS, \"" + name + "\");";
    }

    /**
     * Put the present startup script, and the settings it reads, in an index.html that has an earlier one.
     */
    private static void index(Path file, List<String> versions, Path out) throws IOException {
        final String html = Files.readString(file);
        final String name = file.toString().substring(file.toString().lastIndexOf("src/main/frontend".replace("/", file.getFileSystem().getSeparator())));
        final String eol = html.contains("\r\n") ? "\r\n" : "\n";
        String text = html.replace("\r\n", "\n");
        final String kiss = read(Path.of("src/main/frontend/index.html"));
        final List<String> now = scripts(kiss);
        final List<String> mine = scripts(text);
        if (mine.equals(now) || !text.contains("kiss/"))
            return;
        boolean known = false;
        final Set<String> comments = new HashSet<>();
        for (String version : versions) {
            known |= mine.equals(scripts(version));
            final Matcher c = COMMENT.matcher(version);
            while (c.find())
                comments.add(c.group());
        }
        if (mine.size() != 1 || now.size() != 1 || !mine.get(0).contains("kiss/bootstrap.js")) {
            System.out.println("NOTE: " + name + " starts the front end in a way older than kiss/bootstrap.js.  It was not changed.");
            System.out.println("      Compare it with the one in Kiss; this version of the front end may not work with it.");
            return;
        }
        if (!known) {
            System.out.println("NOTE: the script in " + name + " was changed by the application, so it was not replaced.");
            return;
        }
        text = text.replace(mine.get(0), now.get(0));
        //  The comment that explains the settings, if it is as Kiss had it
        final String explanation = commentWith(kiss, "app-mode");
        final String before = commentWith(text, "kiss-cache-control");
        if (explanation != null && before != null && comments.contains(before))
            text = text.replace(before, explanation);
        text = text.replace("<meta name=\"kiss-version\"", "<meta name=\"app-version\"");
        text = text.replaceAll("<meta name=\"kiss-cache-control\" content=\"true\">([ \\t]*<!--.*?-->)?", "<meta name=\"app-mode\" content=\"production\">");
        text = text.replaceAll("<meta name=\"kiss-cache-control\" content=\"[^\"]*\">([ \\t]*<!--.*?-->)?", "<meta name=\"app-mode\" content=\"development\">");
        if (!text.contains("<meta name=\"app-version\"") || !text.contains("<meta name=\"app-mode\"")) {
            System.out.println("NOTE: " + name + " lacks the app-version or app-mode setting, so its script was not replaced.");
            return;
        }
        Files.createDirectories(out);
        Files.writeString(out.resolve("index.html"), text.replace("\n", eol));
        System.out.println(name + ": startup script replaced with the present one");
    }

    private static String commentWith(String html, String word) {
        final Matcher m = COMMENT.matcher(html);
        while (m.find())
            if (m.group().contains(word))
                return m.group();
        return null;
    }

    private static List<String> scripts(String html) {
        final List<String> found = new ArrayList<>();
        final Matcher m = SCRIPT.matcher(COMMENT.matcher(html).replaceAll(""));
        while (m.find())
            found.add(m.group(1));
        return found;
    }

    private static String read(Path file) throws IOException {
        return Files.readString(file).replace("\r\n", "\n");
    }

    private static List<String> readAll(Path dir) throws IOException {
        final List<String> all = new ArrayList<>();
        try (DirectoryStream<Path> files = Files.newDirectoryStream(dir)) {
            for (Path file : files)
                all.add(read(file));
        }
        return all;
    }
}
