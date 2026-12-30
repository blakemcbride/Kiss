/*
 * Author: Blake McBride
 * Date: 12/29/26
 *
 * The build system is made up of four classes as follows:
 *
 *     BuildUtils     -  the generic build utilities (usable outside Kiss)
 *     KissBuildUtils -  build procedures common to all Kiss-framework applications
 *     KissTasks      -  the tasks and dependencies common to all Kiss-framework applications
 *     Tasks          -  what is particular to one application
 */

package org.kissweb;

import java.io.File;
import java.util.Map;
import java.util.TreeMap;

import static org.kissweb.BuildUtils.*;
import static org.kissweb.KissBuildUtils.*;

/**
 * The build tasks every Kiss application has, and the libraries Kiss needs.
 * <br><br>
 * An application's <code>Tasks</code> class extends this one.  Every public method with no arguments
 * is a task, here and in the application's class.  A task named <code>abcDef</code> is run
 * with <code>bld abc-def</code>.
 * <br><br>
 * The tasks are instance methods, so an application changes one by overriding it, and
 * uses the original through <code>super</code>.
 */
public class KissTasks {

    /** The version of Groovy Kiss is built with. */
    public static final String groovyVer = "4.0.33";
    /** The version of the PostgreSQL driver Kiss is built with. */
    public static final String postgresqlVer = "42.7.14";
    /** The version of Tomcat Kiss is built with. */
    public static final String tomcatVer = "11.0.18";
    /** The version of Log4j Kiss is built with. */
    public static final String log4jVer = "2.26.1";
    /** The version of the servlet API Kiss is built with. */
    public static final String servletVer = "6.1.0";
    /** The version of JUnit Jupiter Kiss is tested with. */
    public static final String junitVer = "5.11.0";
    /** The version of the JUnit platform Kiss is tested with. */
    public static final String junitPlatformVer = "1.11.0";

    //  Jars shipped with an application rather than downloaded.  The versions are
    //  named here because pom.xml describes them to the IDE by path.
    /** The version of ABCL shipped with Kiss. */
    public static final String abclVer = "1.0";
    /** The version of commons-compress shipped with Kiss. */
    public static final String commonsCompressVer = "1.27.1";
    /** The version of commons-io shipped with Kiss. */
    public static final String commonsIoVer = "2.16.1";
    /** The version of commons-lang3 shipped with Kiss. */
    public static final String commonsLang3Ver = "3.18.0";

    /** Where the jar files are at compile time. */
    public static final String LIBS = "libs";
    /** Where everything the build makes goes. */
    public static final String BUILDDIR = "work";
    /** The unpacked war file. */
    public static final String explodedDir = BUILDDIR + "/exploded";
    /** The file name of the PostgreSQL driver. */
    public static final String postgresqlJar = "postgresql-" + postgresqlVer + ".jar";
    /** The file name of Groovy. */
    public static final String groovyJar = "groovy-" + groovyVer + ".jar";

    //  Bounds of the machine-written region of pom.xml.  See the pom task.
    private static final String POM_FILE = "pom.xml";
    private static final String POM_BEGIN = "<!-- BEGIN GENERATED DEPENDENCIES -->";
    private static final String POM_END = "<!-- END GENERATED DEPENDENCIES -->";

    //  What the build put in the exploded directory and in the local tomcat
    private static final String FRONTEND = "src/main/frontend";
    private static final String STAGED_FILES = BUILDDIR + "/staged-files";
    private static final String DEPLOYED_FILES = "tomcat/deployed-files";

    private static final String MAVEN = "https://repo1.maven.org/maven2/";

    /** The jars the build downloads.  Set by {@link #run}. */
    protected ForeignDependencies foreignLibs;
    /** The jars that are in {@link #LIBS} already.  Set by {@link #run}. */
    protected LocalDependencies localLibs;

    /**
     * Create the tasks.  Nothing is done until {@link #run} is called.
     */
    public KissTasks() {
    }

    /**
     * Run the task named on the command line.  An application's <code>main</code> calls this.
     * <br><br>
     * The four development ports are consecutive: front end = portBase, back end = portBase+1,
     * Tomcat shutdown = portBase+2, JDWP debug = portBase+3.  Give each Kiss application a unique base and they
     * can all run in development mode at the same time.  The -dp/-bp/-sp/-fp options
     * override individual ports.
     *
     * @param args the command line
     * @param portBase the first of the application's four development ports
     * @throws Exception if the build system fails
     */
    public void run(String[] args, int portBase) throws Exception {
        setPortBase(portBase);
        args = consumePortOptions(args);

        foreignLibs = new ForeignDependencies();
        coreDependencies(foreignLibs);
        databaseDrivers(foreignLibs);
        applicationDependencies(foreignLibs);
        testDependencies(foreignLibs);

        localLibs = new LocalDependencies();
        localLibs.add(LIBS, "abcl.jar");
        //  BuildUtils is part of Kiss and needs these.
        localLibs.add(LIBS, "commons-compress-" + commonsCompressVer + ".jar");
        localLibs.add(LIBS, "commons-io-" + commonsIoVer + ".jar");
        localLibs.add(LIBS, "commons-lang3-" + commonsLang3Ver + ".jar");
        if (!KissJar.isSource())
            localLibs.add(LIBS, "Kiss.jar");
        applicationLocalDependencies(localLibs);

        BuildUtils.build(args, this, LIBS);
    }

    // ---------------------------------------------------------------------------------------
    //  What an application may override
    // ---------------------------------------------------------------------------------------

    /**
     * The downloaded jars Kiss itself needs.
     *
     * @param dep the list to add to
     */
    protected void coreDependencies(ForeignDependencies dep) {
        dep.add(LIBS, MAVEN + "com/mchange/c3p0/0.14.1/c3p0-0.14.1.jar");
        dep.add(LIBS, MAVEN + "com/mchange/mchange-commons-java/0.6.1/mchange-commons-java-0.6.1.jar");
        dep.add(LIBS, MAVEN + "org/apache/groovy/groovy/" + groovyVer + "/" + groovyJar);
        dep.add(LIBS, MAVEN + "jakarta/servlet/jakarta.servlet-api/" + servletVer + "/jakarta.servlet-api-" + servletVer + ".jar");
        dep.add(LIBS, MAVEN + "org/apache/logging/log4j/log4j-core/" + log4jVer + "/log4j-core-" + log4jVer + ".jar");
        dep.add(LIBS, MAVEN + "org/apache/logging/log4j/log4j-api/" + log4jVer + "/log4j-api-" + log4jVer + ".jar");
        dep.add(LIBS, MAVEN + "org/slf4j/slf4j-api/1.7.30/slf4j-api-1.7.30.jar");
        dep.add(LIBS, MAVEN + "org/slf4j/slf4j-simple/1.7.30/slf4j-simple-1.7.30.jar");
        dep.add(LIBS, MAVEN + "org/apache/pdfbox/pdfbox/3.0.5/pdfbox-3.0.5.jar");
        dep.add(LIBS, MAVEN + "org/apache/pdfbox/fontbox/3.0.5/fontbox-3.0.5.jar");
        dep.add(LIBS, MAVEN + "org/apache/pdfbox/pdfbox-io/3.0.5/pdfbox-io-3.0.5.jar");
        dep.add(LIBS, MAVEN + "com/drewnoakes/metadata-extractor/2.19.0/metadata-extractor-2.19.0.jar");
        dep.add(LIBS, MAVEN + "com/adobe/xmp/xmpcore/6.1.11/xmpcore-6.1.11.jar");
    }

    /**
     * The database drivers.  By default, all those that can be downloaded.  An application that uses
     * only some of them overrides this and calls {@link #postgresql}, {@link #sqlite},
     * {@link #sqlServer} or {@link #oracle}.  The OAuth authorization server and
     * client keep their data in SQLite whatever database the application uses.
     * <br><br>
     * The MySQL driver is not available for download and must be put in {@link #LIBS} by hand.
     *
     * @param dep the list to add to
     */
    protected void databaseDrivers(ForeignDependencies dep) {
        postgresql(dep);
        sqlite(dep);
        sqlServer(dep);
        oracle(dep);
    }

    /**
     * The downloaded jars the application needs in addition to those of Kiss.
     *
     * @param dep the list to add to
     */
    protected void applicationDependencies(ForeignDependencies dep) {
    }

    /**
     * The jars the application keeps in {@link #LIBS} itself and compiles against.
     *
     * @param dep the list to add to
     */
    protected void applicationLocalDependencies(LocalDependencies dep) {
    }

    /**
     * The downloaded jars used to run the unit tests.
     *
     * @param dep the list to add to
     */
    protected void testDependencies(ForeignDependencies dep) {
        dep.add(LIBS, MAVEN + "org/junit/jupiter/junit-jupiter/" + junitVer + "/junit-jupiter-" + junitVer + ".jar");
        dep.add(LIBS, MAVEN + "org/junit/jupiter/junit-jupiter-params/" + junitVer + "/junit-jupiter-params-" + junitVer + ".jar");
        dep.add(LIBS, MAVEN + "org/junit/jupiter/junit-jupiter-api/" + junitVer + "/junit-jupiter-api-" + junitVer + ".jar");
        dep.add(LIBS, MAVEN + "org/junit/jupiter/junit-jupiter-engine/" + junitVer + "/junit-jupiter-engine-" + junitVer + ".jar");
        dep.add(LIBS, MAVEN + "org/apiguardian/apiguardian-api/1.1.2/apiguardian-api-1.1.2.jar");
        dep.add(LIBS, MAVEN + "org/junit/platform/junit-platform-console/" + junitPlatformVer + "/junit-platform-console-" + junitPlatformVer + ".jar");
        dep.add(LIBS, MAVEN + "org/junit/platform/junit-platform-console-standalone/" + junitPlatformVer + "/junit-platform-console-standalone-" + junitPlatformVer + ".jar");
    }

    /**
     * Describe in pom.xml the jars that are not downloaded.
     *
     * @param pom the list to add to
     * @param libPath the directory of the jars as pom.xml must state it
     */
    protected void pomLocalJars(MavenDependencies pom, String libPath) {
        pom.addSystem("org.abcl", "abcl", abclVer, libPath + "/abcl.jar")
                .addSystem("org.apache.commons", "commons-compress", commonsCompressVer,
                        libPath + "/commons-compress-" + commonsCompressVer + ".jar")
                .addSystem("commons-io", "commons-io", commonsIoVer,
                        libPath + "/commons-io-" + commonsIoVer + ".jar")
                .addSystem("org.apache.commons", "commons-lang3", commonsLang3Ver,
                        libPath + "/commons-lang3-" + commonsLang3Ver + ".jar");
        if (!KissJar.isSource())
            pom.addSystem("org.kissweb", "kiss", KissJar.version().replaceAll(" .*", ""), libPath + "/Kiss.jar");
    }

    /**
     * Whether the application uses the Kiss front end.  If not, its files are not unpacked from Kiss.jar, and
     * the front-end development server is not used.  Whatever the application has in src/main/frontend is still
     * part of it, and is served by Tomcat.
     * <br><br>
     * By default, true if the index.html of one of the {@link #frontendDirectories()} refers to the kiss directory.
     *
     * @return true if it does
     */
    protected boolean usesFrontend() {
        for (String dir : frontendPaths())
            if (KissJar.indexUsesKiss(dir))
                return true;
        return false;
    }

    /**
     * Where the application's Kiss front ends are.  Each of these directories has its own index.html and
     * SystemInfo.js, and Kiss's files are unpacked from Kiss.jar into each.  Everything else in
     * src/main/frontend, such as a front end made with something other than Kiss, is served as it is.
     * <br><br>
     * The names are relative to src/main/frontend.  By default there is one, which is src/main/frontend itself,
     * named by an empty string.
     *
     * @return the directories
     */
    protected String[] frontendDirectories() {
        return new String[]{""};
    }

    /**
     * Where the Kiss front ends are in what is built: each empty or ending with a slash.
     */
    private String[] frontendPrefixes() {
        final String[] dirs = frontendDirectories();
        final String[] prefixes = new String[dirs.length];
        for (int i = 0; i < dirs.length; i++) {
            final String dir = dirs[i].replaceAll("^/+|/+$", "");
            if (!dir.isEmpty() && !exists(FRONTEND + "/" + dir + "/index.html"))
                throw new RuntimeException("frontendDirectories() in Tasks.java names " + dir + ", but there is no "
                        + FRONTEND + "/" + dir + "/index.html");
            prefixes[i] = dir.isEmpty() ? "" : dir + "/";
        }
        return prefixes;
    }

    /**
     * The source directories of the Kiss front ends.
     */
    private String[] frontendPaths() {
        final String[] paths = frontendPrefixes();
        for (int i = 0; i < paths.length; i++)
            paths[i] = (FRONTEND + "/" + paths[i]).replaceAll("/$", "");
        return paths;
    }

    /**
     * Unpack what Kiss.jar has that must be on disk.
     */
    private void unpackKiss() {
        if (!KissJar.isSource())
            KissJar.unpack(usesFrontend() ? frontendPaths() : new String[0]);
    }

    /**
     * Whether the application has a back end.  If not, it is a front end that uses the back end of another
     * application: no jars are downloaded, Tomcat is not used, and the war file has only the front end.
     * <br><br>
     * By default, true if the application has a src/main/backend directory.
     *
     * @return true if it does
     */
    protected boolean usesBackend() {
        return exists("src/main/backend");
    }

    /**
     * The file name of the war file.
     *
     * @return the file name, without a directory
     */
    protected String warName() {
        return "Kiss.war";
    }

    /**
     * The name of what the <code>dist</code> task makes: the zip file, without its extension, and the
     * directory in it.  By default, that of the war file.
     *
     * @return the name
     */
    protected String distName() {
        return warName().replaceAll("\\.war$", "");
    }

    /**
     * Called when the system has been built into a directory, for an application that has something to add.
     *
     * @param dir the directory, {@link #explodedDir}
     */
    protected void afterStage(String dir) {
    }

    // ---------------------------------------------------------------------------------------
    //  Database drivers
    // ---------------------------------------------------------------------------------------

    /**
     * Add the PostgreSQL driver.
     *
     * @param dep the list to add to
     */
    protected static void postgresql(ForeignDependencies dep) {
        dep.add(LIBS, MAVEN + "org/postgresql/postgresql/" + postgresqlVer + "/" + postgresqlJar);
    }

    /**
     * Add the SQLite driver.
     *
     * @param dep the list to add to
     */
    protected static void sqlite(ForeignDependencies dep) {
        dep.add(LIBS, MAVEN + "org/xerial/sqlite-jdbc/3.55.0.0/sqlite-jdbc-3.55.0.0.jar");
    }

    /**
     * Add the Microsoft SQL Server driver.
     *
     * @param dep the list to add to
     */
    protected static void sqlServer(ForeignDependencies dep) {
        dep.add(LIBS, MAVEN + "com/microsoft/sqlserver/mssql-jdbc/13.6.0.jre11/mssql-jdbc-13.6.0.jre11.jar");
    }

    /**
     * Add the Oracle driver.
     *
     * @param dep the list to add to
     */
    protected static void oracle(ForeignDependencies dep) {
        dep.add(LIBS, MAVEN + "com/oracle/ojdbc/ojdbc10/19.3.0.0/ojdbc10-19.3.0.0.jar");
    }

    // ---------------------------------------------------------------------------------------
    //  Tasks
    // ---------------------------------------------------------------------------------------

    /**
     * Display a list of valid tasks.  It is called by the build system
     * when the user selects the 'list-tasks' task.
     * <br><br>
     * The build system expects this method to be named listTasks.
     *
     * @see BuildUtils#build
     */
    public void listTasks() {
        println("");
        final boolean backend = usesBackend();
        final boolean frontend = usesFrontend() || !backend;
        println("develop                  build and run the entire system in the foreground");
        if (backend)
            println("start-backend            build and run backend in the background");
        if (frontend)
            println("start-frontend           build and run frontend in the background");
        if (backend)
            println("stop-backend             stop the background backend");
        if (frontend)
            println("stop-frontend            stop the background frontend");
        println("build                    build the entire system but don't run it");
        println("war                      create deployable war file");
        if (backend)
            println("dist                     create a zip file of the application and Tomcat that needs only Java to run");

        println("");
        println("clean                    remove all compiled files");
        println("realclean                + remove downloaded jar files, tomcat, and the files unpacked from Kiss.jar");
        println("ideclean                 + IDE files");
        println("");

        if (backend) {
            println("javadoc                  build javadoc files");
            println("");

            println("libs                     download foreign jar files");
            println("setup-tomcat             set up tomcat");
            println("unit-tests               build the system for unit testing (KissUnitTest.jar)");
            println("");
        }
        println("Options (any position):");
        printPortOptions();
        println("");
    }

    /**
     * Display the options consumed before task dispatch (the port overrides).
     * It is called by the build system as part of the 'help' output.
     * <br><br>
     * The build system expects this method to be named listOptions.
     *
     * @see BuildUtils#build
     */
    public void listOptions() {
        printPortOptions();
    }

    /**
     * Build the whole system
     * <br><br>
     * 1. download needed jar files<br>
     * 2. build the system into a deployable war file<br>
     * 3. set up a local tomcat server<br>
     * 4. deploy the war file to the local tomcat<br>
     * 5. build JavaDocs
     */
    public void build() {
        war();
        if (!usesBackend())
            return;
        setupTomcat();
        deployWar();
        javadoc();
    }

    /**
     * Download needed foreign libraries, and unpack what Kiss.jar has that must be on disk
     */
    public void libs() {
        unpackKiss();
        if (!usesBackend())
            return;
        downloadAll(foreignLibs);
        pom();
    }

    /**
     * Rewrite the dependency list in pom.xml from the dependencies this build actually
     * uses, so the two cannot drift apart.
     * <br><br>
     * Maven does not build Kiss; pom.xml exists to describe the project to an IDE and to
     * repository scanners.  Nothing exercises it, so when it was maintained by hand it
     * quietly fell behind, and entries that no build had used for some time were still
     * reported against the project as though they were real.  Everything between the
     * markers is therefore machine-written from {@link #foreignLibs} and
     * {@link #pomLocalJars}; the rest of the file, including the whole build element,
     * is left alone.
     * <br><br>
     * This runs as part of libs, so an ordinary build keeps pom.xml current.  The file is
     * rewritten only when its content actually changes.
     */
    public void pom() {
        if (!exists(POM_FILE))
            return;
        try {
            if (!java.nio.file.Files.readString(new File(POM_FILE).toPath()).contains(POM_BEGIN)) {
                printlnIfVerbose(POM_FILE + " has no region for generated dependencies and is left alone");
                return;
            }
        } catch (java.io.IOException e) {
            throw new RuntimeException("error reading " + POM_FILE, e);
        }
        final String libPath = "${project.basedir}/" + LIBS;
        final MavenDependencies pom = new MavenDependencies()
                .testScope("junit-jupiter", "junit-jupiter-api", "junit-jupiter-engine",
                           "junit-jupiter-params", "junit-platform-console",
                           "junit-platform-console-standalone", "apiguardian-api")
                .add(foreignLibs);
        pomLocalJars(pom, libPath);
        pom.writeInto(POM_FILE, POM_BEGIN, POM_END);
    }

    /**
     * Build the system for unit testing. (KissUnitTest.jar)
     */
    public void unitTests() {
        if (noBackend())
            return;
        final String name = "KissUnitTest";
        final String workDir = BUILDDIR + "/" + name;
        final String jarName = workDir + ".jar";
        final String classes = BUILDDIR + "/test-classes";
        libs();
        rmTree(classes);
        if (KissJar.isSource())
            buildFramework(classes);
        else {
            unJar(classes, KissJar.JAR);
            rmTree(classes + "/META-INF");
            rmTree(classes + "/.tags");
        }
        // Tests may use precompiled classes.
        buildJava("src/main/precompiled", classes, localLibs, foreignLibs, classes);
        if (exists("src/test/core"))
            buildJava("src/test/core", classes, localLibs, foreignLibs, classes);
        rmTree(workDir);
        rm(jarName);
        // The optional Morendo rule engine (org.kissweb.rules), if the application has it.  It goes in
        // before Kiss so that a file both jars carry (log4j2.xml) ends up as Kiss's.  Without the
        // jar the rule tests skip themselves.
        final File[] morendo = new File(LIBS).listFiles((dir, fname) -> fname.startsWith("morendo-core-") && fname.endsWith(".jar"));
        if (morendo != null && morendo.length > 0)
            unJar(workDir, morendo[0].getPath());

        copyTreeForce(classes, workDir);
        if (exists(LIBS + "/" + postgresqlJar))
            unJar(workDir, LIBS + "/" + postgresqlJar);

        // SQLite driver, so tests that need a throwaway database (the OAuth store, column metadata) can run.
        for (File sqlite : new File(LIBS).listFiles((dir, fname) -> fname.startsWith("sqlite-jdbc-") && fname.endsWith(".jar")))
            unJar(workDir, sqlite.getPath());

        // Kiss core (src/main/core) has depended on Log4j 2.x for logging (Cron, PDF, MCPServerBase,
        // RestServerBase, Crypto, ...) since well before unit tests existed for any of those classes.
        // Bundle it here so a test that touches any such class can actually initialize it - without
        // this, running KissUnitTest.jar throws NoClassDefFoundError on org.apache.logging.log4j.LogManager
        // the first time a test loads a core class with a static Logger field.
        unJar(workDir, LIBS + "/log4j-api-" + log4jVer + ".jar");
        unJar(workDir, LIBS + "/log4j-core-" + log4jVer + ".jar");

        // PDFBox, which org.kissweb.Image refers to.
        unJar(workDir, LIBS + "/pdfbox-3.0.5.jar");
        unJar(workDir, LIBS + "/pdfbox-io-3.0.5.jar");

        // Several oauth/* classes under test implement/reference jakarta.servlet types (they are
        // normally run inside Tomcat, which provides this API) - bundle it here too so those classes
        // can be loaded standalone, outside a servlet container.
        unJar(workDir, LIBS + "/jakarta.servlet-api-" + servletVer + ".jar");

        // jUnit stuff
        unJar(workDir, LIBS + "/junit-jupiter-engine-" + junitVer + ".jar");
        unJar(workDir, LIBS + "/junit-jupiter-api-" + junitVer + ".jar");
        unJar(workDir, LIBS + "/junit-jupiter-params-" + junitVer + ".jar");
        unJar(workDir, LIBS + "/junit-platform-console-" + junitPlatformVer + ".jar");
        unJar(workDir, LIBS + "/junit-platform-console-standalone-" + junitPlatformVer + ".jar");

        unJar(workDir, LIBS + "/" + groovyJar);
        rm(workDir + "/META-INF/MANIFEST.MF");
        writeToFile(workDir + "/META-INF/MANIFEST.MF", "Manifest-Version: 1.0\nMain-Class: org.junit.platform.console.ConsoleLauncher\nClass-Path: KissUnitTest.jar\n");
        createJar(workDir, jarName);
        rmTree(workDir);
        rmTree(classes);
    }

    /**
     * Display the version of Kiss.  It is called by the build system as part of the 'version' output.
     */
    public void listVersion() {
        println("Kiss " + (KissJar.isSource() ? "from source" : KissJar.version()));
    }

    /**
     * Remove what was built from files that have since been deleted.  Otherwise a deleted service, for example,
     * would stay in the war file, where it could still be called.
     */
    private void removeDeletedFromStage() {
        final Map<String, String> files = new TreeMap<>();
        listFiles(files, FRONTEND, "", null);
        if (usesBackend()) {
            listFiles(files, "src/main/backend", "WEB-INF/backend/", null);
            listFiles(files, LIBS, "WEB-INF/lib/", null);
            for (String dir : new String[]{"src/main/core", "src/main/precompiled", "src/test/core"})
                listFiles(files, dir, dir + "/", null);
        }
        if (!exists(STAGED_FILES))
            rmTree(explodedDir);    //  What is there is not known.
        boolean code = false;
        for (String name : removeDeleted(explodedDir, STAGED_FILES, files))
            code = code || name.startsWith("src/");
        //  The classes a source file produced are not known, so all are made again.
        if (code) {
            rmTree(explodedDir + "/WEB-INF/classes");
            rmTree(explodedDir + "/WEB-INF/test-classes");
        }
    }

    /**
     * Bring the local tomcat up to date with the exploded directory.
     */
    private void copyToTomcat() {
        final String root = "tomcat/webapps/ROOT";
        final Map<String, String> files = new TreeMap<>();
        //  The backend directory there can also hold data made at run time.
        listFiles(files, explodedDir, "", "WEB-INF/backend/");
        removeDeleted(root, DEPLOYED_FILES, files);
        copyTree(explodedDir, root);
        for (String prefix : frontendPrefixes())
            stampSameOriginBackend(root + "/" + prefix);
    }

    /**
     * Put a web.xml in the exploded directory: the application's src/main/WEB-INF/name if it has one, otherwise
     * the one of Kiss.
     */
    private void stageWebXml(String name) {
        final String dest = explodedDir + "/WEB-INF/web.xml";
        final String own = "src/main/WEB-INF/" + name;
        if (exists(own))
            copyForce(own, dest);
        else if (KissJar.isSource())
            copyForce("src/main/core/WEB-INF/" + name, dest);
        else
            KissJar.copyResource(name, dest);
    }

    /**
     * Check each index.html against this version of Kiss.
     *
     * @return what is wrong, or null
     */
    private String checkIndex() {
        if (!KissJar.isSource())
            for (String dir : frontendPaths()) {
                final String problem = KissJar.checkIndex(dir);
                if (problem != null)
                    return problem;
            }
        return null;
    }

    /**
     * Tell the developer if the application's index.html will not work with this version of Kiss.
     */
    private void warnIndex() {
        final String problem = checkIndex();
        if (problem != null)
            println("\n***** WARNING *****\n" + problem + "\n");
    }

    /**
     * Compile the Kiss framework, with the files that belong next to its classes.
     */
    private void buildFramework(String classes) {
        buildJava("src/main/core", classes, localLibs, foreignLibs, null);
        copyRegex("src/main/core/org/kissweb/lisp", classes + "/org/kissweb/lisp", ".*\\.lisp", null, false);
        copy("src/main/core/log4j2.xml", classes);
    }

    /**
     * Build the system into explodedDir
     */
    public void buildSystem() {
        libs();
        if (!KissJar.isSource())
            KissJar.removeStale(frontendPrefixes());
        removeDeletedFromStage();
        if (exists(FRONTEND))
            copyTree(FRONTEND, explodedDir);
        writeToFile(explodedDir + "/META-INF/MANIFEST.MF", "Manifest-Version: 1.0\n");
        if (!usesBackend()) {
            afterStage(explodedDir);
            return;
        }
        // Exclude oauth.db (and SQLite's transactional sidecar files) ---
        // these are the runtime persistence files for the OAuth
        // authorization server.  They only exist in the deployed
        // location; clobbering them from source would lose all registered
        // clients, refresh tokens, and signing keys.  The legacy oauth.ini
        // is excluded for the same reason (any leftover file from a
        // pre-SQLite deployment).
        copyTreeRegex("src/main/backend", explodedDir + "/WEB-INF/backend", null,
                "oauth\\.(db|ini)(-(journal|wal|shm))?");
        copyTree(LIBS, explodedDir + "/WEB-INF/lib");
        if (KissJar.isSource())
            buildFramework(explodedDir + "/WEB-INF/classes");
        // Precompiled must be built before the tests: unit tests may reference
        // precompiled classes, so those classes must already be on the classpath
        // when src/test/core is compiled.
        buildJava("src/main/precompiled", explodedDir + "/WEB-INF/classes", localLibs, foreignLibs, explodedDir + "/WEB-INF/classes");
        if (exists("src/test/core"))
            buildJava("src/test/core", explodedDir + "/WEB-INF/test-classes", localLibs, foreignLibs, explodedDir + "/WEB-INF/classes");
        //  Ahead of the one in Kiss.jar on the class path.
        if (exists("src/main/WEB-INF/log4j2.xml"))
            copyForce("src/main/WEB-INF/log4j2.xml", explodedDir + "/WEB-INF/classes/log4j2.xml");
        rm(explodedDir + "/WEB-INF/lib/jakarta.servlet-api-4.0.1.jar");
        stageWebXml("web-unsafe.xml");
        afterStage(explodedDir);
    }

    /**
     * Build the system and create the deployable WAR file.
     */
    public void war() {
        final boolean backend = usesBackend();
        buildSystem();
        final String problem = checkIndex();
        if (problem != null)
            throw new RuntimeException(problem);
        final String[] prefixes = frontendPrefixes();
        for (String prefix : prefixes)
            if (exists(explodedDir + "/" + prefix + "index.html"))
                stampVersion(explodedDir + "/" + prefix, backend);
        if (!backend)
            for (String dir : frontendPaths())
                if (!KissJar.setsBackendUrl(dir))
                    println("\n***** WARNING *****\nSystemInfo.backendUrl is not set in " + dir + "/SystemInfo.js, so the front end in\n"
                            + "the war file will look for the back end at its own address.\n");
        if (backend)
            stageWebXml("web-secure.xml");
        createJar(explodedDir, BUILDDIR + "/" + warName());
        if (backend)
            stageWebXml("web-unsafe.xml");
        // Un-stamp the staged frontend files.  stampVersion() rewrote these in place
        // (production cache-busting); the WAR has already captured the stamped copies.
        // copyTree() in a later buildSystem() is mtime-incremental and would NOT overwrite
        // the newer stamped files with the older source, so without this restore a
        // subsequent 'develop' would silently run with production busting (stale ?ver,
        // double index.html load).  copyForce overwrites regardless of mtime.  Mirrors
        // the web.xml secure->jar->unsafe swap above.
        for (String prefix : prefixes)
            for (String name : new String[]{prefix + "index.html", prefix + "SystemInfo.js"})
                if (exists(FRONTEND + "/" + name))
                    copyForce(FRONTEND + "/" + name, explodedDir + "/" + name);
    }

    /**
     * Create a zip file that has the application, Tomcat, and scripts to start and stop them, for running the
     * application on a computer that has only Java.  It is named by {@link #distName()} and uses the
     * application's back-end port.
     */
    public void dist() {
        if (noBackend())
            return;
        war();
        final String zipFile = BUILDDIR + "/" + distName() + ".zip";
        createDistribution(tomcatVer, BUILDDIR + "/" + warName(), distName(), zipFile);
        println("Created " + zipFile + ".  The application will be at http://localhost:" + backendPort);
    }

    private void deployWar() {
        copy(BUILDDIR + "/" + warName(), "tomcat/webapps/ROOT.war");
    }

    /**
     * Remove a previously deployed production WAR from the local tomcat.
     * <br><br>
     * 'build' deploys the production WAR (web-secure.xml, stamped cache-busting) as
     * tomcat/webapps/ROOT.war.  If it is left there, tomcat re-explodes it over the ROOT
     * directory at startup, replacing the development tree copied there by
     * develop/start-backend — most visibly web.xml, whose production CORS allow-list
     * rejects the cross-origin development front-end.  Development runs from the exploded
     * tree, so the dev-run tasks remove the WAR before starting tomcat.
     */
    private void removeDeployedWar() {
        rm("tomcat/webapps/ROOT.war");
    }

    /**
     * Unpack and install tomcat
     */
    public void setupTomcat() {
        if (noBackend())
            return;
        installTomcat(tomcatVer);
    }

    /**
     * Build and run both the front-end and back-end synchronously
     * <br><br>
     * 1. download needed jar files<br>
     * 2. build the system into a deployable war file<br>
     * 3. set up a local tomcat server<br>
     * 4. deploy the war file to the local tomcat<br>
     * 5. run the local tomcat backend<br>
     * 6. run the local tomcat frontend, if the application has one<br>
     * <br>
     * If the application has no back end, only the front end is run.
     */
    public void develop() {
        if (!usesBackend()) {
            developFrontend();
            return;
        }
        final boolean frontend = usesFrontend();
        Process proc = null;
        buildSystem();
        setupTomcat();
        removeDeployedWar();
        copyToTomcat();
        if (isWindows)
            runWait(true, "tomcat\\bin\\debug.cmd");
        else
            runWait(true, "tomcat/bin/debug");
        if (frontend)
            proc = runBackground("java -jar SimpleWebServer.jar -d " + FRONTEND + " -p " + frontendPort);
        println("***** SERVER IS RUNNING *****");
        warnIndex();
        println("Server log can be viewed at " + cwd() + "/tomcat/logs/catalina.out or via the view-log command");
        if (frontend)
            showAddresses();
        else
            println("The backend is at http://localhost:" + backendPort);
        println("The app can also be debugged at port " + debugPort);
        println("hit any key to stop tomcat");
        readChar();
        shutdownTomcat();
        if (proc != null)
            killProcess(proc);
    }

    /**
     * Tell the developer the addresses to browse to.  Called when develop has started the front-end server.
     * By default, it shows the address of each of the {@link #frontendDirectories()}.
     */
    protected void showAddresses() {
        final String note = usesBackend() ? "   (do not use port " + backendPort + ")" : "";
        for (String prefix : frontendPrefixes())
            println("You can browse to http://localhost:" + frontendPort + (prefix.isEmpty() ? "" : "/" + prefix) + note);
    }

    /**
     * Run a front end that has no back end of its own.
     */
    private void developFrontend() {
        libs();
        final Process proc = runBackground("java -jar SimpleWebServer.jar -d " + FRONTEND + " -p " + frontendPort);
        println("***** SERVER IS RUNNING *****");
        warnIndex();
        showAddresses();
        println("The backend this front end uses must be running too");
        println("hit any key to stop the server");
        readChar();
        killProcess(proc);
    }

    /**
     * Build and run the back-end asynchronously
     * <br><br>
     * 1. download needed jar files<br>
     * 2. build the system into a deployable war file<br>
     * 3. set up a local tomcat server<br>
     * 4. deploy the war file to the local tomcat<br>
     * 5. run the local tomcat backend<br>
     */
    public void startBackend() {
        if (noBackend())
            return;
        buildSystem();
        setupTomcat();
        removeDeployedWar();
        copyToTomcat();
        if (isWindows)
            runWait(true, "tomcat\\bin\\debug.cmd");
        else
            runWait(true, "tomcat/bin/debug");
        println("***** SERVER IS RUNNING *****");
        warnIndex();
        println("Server log can be viewed at " + cwd() + "/tomcat/logs/catalina.out or via the view-log command");
        println("The backend is at http://localhost:" + backendPort);
        println("The app can also be debugged at port " + debugPort);
        println("To stop the backend, type 'bld stop-backend'");
    }

    /**
     * Stop the backend development server
     */
    public void stopBackend() {
        if (noBackend())
            return;
        shutdownTomcat();
    }

    /**
     * Start the frontend development server.
     */
    public void startFrontend() {
        if (noFrontend())
            return;
        unpackKiss();
        runBackground("java -jar SimpleWebServer.jar -d " + FRONTEND + " -p " + frontendPort);
        println("To stop the frontend, type 'bld stop-frontend'");
    }

    /**
     * Stop the front-end development server.
     */
    public void stopFrontend() {
        if (noFrontend())
            return;
        stopFrontendServer();
    }

    /**
     * Tell the developer if there is no front end to start or stop.
     */
    private boolean noFrontend() {
        if (usesFrontend() || !usesBackend())
            return false;
        println("This application has no Kiss front end.  Use 'bld develop' or 'bld start-backend'.");
        return true;
    }

    /**
     * Tell the developer if there is no back end for what was asked.
     */
    private boolean noBackend() {
        if (usesBackend())
            return false;
        println("This application has only a front end.  Use 'bld develop', 'bld start-frontend' or 'bld war'.");
        return true;
    }

    /**
     * build the javdoc files
     */
    public void javadoc() {
        if (noBackend())
            return;
        libs();
        final String overview = exists("JavaDocOverview.html") ? "JavaDocOverview.html" : null;
        if (KissJar.isSource())
            buildJavadoc("src/main/core", LIBS, BUILDDIR + "/javadoc", overview);
        else    //  An application need not document everything, but mistakes in what it does document are shown.
            buildJavadoc("src/main/precompiled", LIBS, BUILDDIR + "/javadoc", overview, "-Xdoclint:all,-missing");
    }

    /**
     * Remove:<br>
     * -- all files that were built<br><br>
     * Do not remove:<br>
     * -- the downloaded jar files, tomcat<br>
     * -- the files unpacked from Kiss.jar<br>
     * -- the IDE files
     */
    public void clean() {
        rmTree(BUILDDIR);
        rmTree("build.work");  // used in the past
        rm("manual/Kiss.log");
        rm("manual/Kiss.aux");
        rm("manual/Kiss.toc");
    }

    /**
     * Remove:<br>
     * -- all files that were built<br>
     * -- the downloaded jar files, tomcat<br>
     * -- the files unpacked from Kiss.jar<br><br>
     * Do not remove:<br>
     * -- the IDE files
     */
    public void realclean() {
        clean();
        if (!KissJar.isSource())
            KissJar.removeUnpacked();
        for (String dir : frontendPaths())
            rmRegex(dir + "/lib", "jquery.*");
        delete(foreignLibs);
        rmTree("tomcat");
        rmRegex(".", "apache-tomcat-.*");
        rm("manual/Kiss.pdf");

        // remove old stuff
        rm("libs/json.jar");
        rmRegex(LIBS, "dynamic-loader-.*\\.jar");
        rmRegex(LIBS, "groovy-.*\\.jar");
        rmRegex(LIBS, "postgresql-.*\\.jar");
        rmRegex(LIBS, "sqlite-jdbc-.*\\.jar");
        rmRegex(LIBS, "log4j-.*\\.jar");

        /* libraries that don't have their version number in the file name
           must be removed from cache.
           Now we must include them with Kiss because they are no longer available through a CDN.
         */
        //removeFromCache("ag-grid-community.noStyle.min.js");
        //removeFromCache("ag-grid.min.css");
        //removeFromCache("ag-theme-balham.min.css");
    }

    /**
     * Remove:<br>
     * -- all files that were built<br>
     * -- the downloaded jar files, tomcat<br>
     * -- the IDE files
     */
    public void ideclean() {
        realclean();

        rmTree(".project");
        rmTree(".settings");
        rmTree(".vscode");

        // IntelliJ
        rmTree(".idea");
        rmTree("out");
        rmRegex(".", ".*\\.iml");
        rmRegex("src", ".*\\.iml");

        // NetBeans
        rmTree("dist");
        rmTree("nbproject");
        rmTree("build");
        rm("nbbuild.xml");
    }
}
