/*
 * Author: Blake McBride
 * Date: 2/16/20
 *
 * I've found that I sometimes spend more time messing with build programs (such 
 * as Maven, Gradle, and others) than the underlying application I am trying to 
 * build.  They all do the normal things very, very easily.  But when you try to
 * go off their beaten path it gets real difficult real fast.  Being sick and
 * tired of this, and having easily built a shell script to build what I want, I
 * needed a more portable solution.  The files in this directory are that solution.
 *
 * It should be noted, however, that unlike a shell script, this build system 
 * does not execute commands that are already done.  In other words, only the 
 * minimum steps necessary to rebuild a system are actually executed.  So, this 
 * build system runs as fast as the others.
 *
 * The build system is made up of three classes as follows:
 *
 *     BuildUtils     -  the generic build utilities (usable outside Kiss)
 *     KissBuildUtils -  build procedures common to all Kiss-framework applications
 *     Tasks          -  the application-specific build procedures (or tasks)
 *
 *    Non-private instance methods with no parameters are considered tasks.
 */

import org.kissweb.BuildUtils;

import static org.kissweb.BuildUtils.*;
import static org.kissweb.KissBuildUtils.*;

/**
 * This class contains the tasks that are executed by the build system.
 * <br><br>
 * The build system finds the names of the tasks through reflection.
 * It also does camelCase conversion.  So a task named abcDef may be evoked
 * as abc-def.
 * <br><br>
 * Each task must be declared as a public static method with no parameters.
 */
public class Tasks {

    /**
     * The base of this application's development port block.  Give each Kiss
     * application a unique base and they can all run in development mode at
     * the same time without port clashes.  The four ports are consecutive:
     * front end = portBase, back end = portBase+1, Tomcat shutdown =
     * portBase+2, JDWP debug = portBase+3.  The -dp/-bp/-sp/-fp command-line
     * options still override individual ports.
     */
    private static int portBase = 8000;

    // Things that change semi-often
    final static String groovyVer = "4.0.33";
    final static String postgresqlVer = "42.7.14";
    final static String tomcatVer = "11.0.18";

    //  Jars shipped with this application rather than downloaded.  The versions are
    //  named here because pom.xml describes them to the IDE by path.
    final static String abclVer = "1.0";
    final static String commonsCompressVer = "1.27.1";
    final static String commonsIoVer = "2.16.1";
    final static String commonsLang3Ver = "3.18.0";
    final static String mysqlConnectorVer = "26.10.0";
    final static String jqueryVer = "3.6.3";

    //  Bounds of the machine-written region of pom.xml.  See the pom task.
    final static String POM_FILE = "pom.xml";
    final static String POM_BEGIN = "<!-- BEGIN GENERATED DEPENDENCIES -->";
    final static String POM_END = "<!-- END GENERATED DEPENDENCIES -->";
    final static String LIBS = "libs";  // compile time location
    final static ForeignDependencies foreignLibs = buildForeignDependencies();
    final static LocalDependencies localLibs = buildLocalDependencies();
    final static String BUILDDIR = "work";
    final static String explodedDir = BUILDDIR + "/" + "exploded";
    final static String postgresqlJar = "postgresql-" + postgresqlVer + ".jar";
    final static String groovyJar = "groovy-" + groovyVer + ".jar";

    /**
     * Main entry point for the build system.  It tells the build system what arguments were passed in
     * and what class contains all the tasks.
     * <br><br>
     * Port-override options (<code>-dp/-bp/-sp/-fp</code>; see
     * <code>KissBuildUtils.consumePortOptions</code>) are consumed here
     * before normal task dispatch.
     *
     * @param args the arguments to the program
     * @throws Exception if exception is thrown
     * @throws InstantiationException if the class cannot be instantiated
     */
    public static void main(String[] args) throws Exception {
        setPortBase(portBase);
        args = consumePortOptions(args);
        BuildUtils.build(args, Tasks.class, LIBS);
    }

    /**
     * Display a list of valid tasks.  It is called by the build system
     * when the user selects the 'list-tasks' task.
     * <br><br>
     * The build system expects this method to be named listTasks.
     *
     * @see BuildUtils#build
     */
    public static void listTasks() {
        println("");
        println("develop                  build and run the entire system in the foreground");
        println("start-backend            build and run backend in the background");
        println("start-frontend           build and run frontend in the background");
        println("stop-backend             stop the background backend");
        println("stop-frontend            stop the background frontend");
        println("build                    build the entire system but don't run it");
        println("war                      create deployable war file");

        println("");
        println("clean                    remove all compiled files");
        println("realclean                + remove downloaded jar files and tomcat");
        println("ideclean                 + IDE files");
        println("");

        println("jar                      build Kiss.jar");
        println("javadoc                  build javadoc files");
        println("kisscmd                  build a command-line executable jar file");
        println("KissGP                   + include Groovy, and the PostgreSQL driver");
        println("");

        println("libs                     download foreign jar files");
        println("setup-tomcat             set up tomcat");
        println("unit-tests               build the system for unit testing (KissUnitTest.jar)");
        println("");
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
    public static void listOptions() {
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
    public static void build() {
        war();
        setupTomcat();
        deployWar();
        javadoc();
    }

    /**
     * This creates a command-line executable jar file that runs the org.kissweb.Main class.
     * You can put your custom code in the org.kissweb.Main class and build the runnable jar.
     * For a possible better solution, see the KissGP target.
     */
    public static void kisscmd() {
        final String targetPath = BUILDDIR + "/cmdline";
        final String manifest = targetPath + "/META-INF/MANIFEST.MF";
        final String jarFile = BUILDDIR + "/kisscmd.jar";
        libs();

        unJarAllLibs(targetPath, localLibs, foreignLibs);
        buildJava("src/main/core", targetPath, localLibs, foreignLibs, null);
        rmTree(targetPath + "/META-INF");
        createManifest(manifest, "org.kissweb.Main");
        createJar(targetPath, jarFile);
    }

    /**
     * Download needed foreign libraries
     */
    public static void libs() {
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
     * markers is therefore machine-written from {@link #foreignLibs} and the locally
     * supplied jars named above; the rest of the file, including the whole build element,
     * is left alone.
     * <br><br>
     * This runs as part of libs, so an ordinary build keeps pom.xml current.  The file is
     * rewritten only when its content actually changes.
     */
    public static void pom() {
        if (!exists(POM_FILE))
            return;
        final String libPath = "${project.basedir}/" + LIBS;
        new MavenDependencies()
                .testScope("junit-jupiter", "junit-jupiter-api", "junit-jupiter-engine",
                           "junit-jupiter-params", "junit-platform-console",
                           "junit-platform-console-standalone", "apiguardian-api")
                .add(foreignLibs)
                //  Shipped with the front end rather than downloaded, but described here so
                //  its version is visible to repository scanners along with everything else.
                .add("org.webjars.bower", "jquery", jqueryVer)
                .addSystem("org.abcl", "abcl", abclVer, libPath + "/abcl.jar")
                .addSystem("org.apache.commons", "commons-compress", commonsCompressVer,
                           libPath + "/commons-compress-" + commonsCompressVer + ".jar")
                .addSystem("commons-io", "commons-io", commonsIoVer,
                           libPath + "/commons-io-" + commonsIoVer + ".jar")
                .addSystem("org.apache.commons", "commons-lang3", commonsLang3Ver,
                           libPath + "/commons-lang3-" + commonsLang3Ver + ".jar")
                //  Oracle removes MySQL drivers from public downloads, so this one is not
                //  downloaded by the build and must be supplied by hand.
                .addSystem("mysql", "mysql-connector-j", mysqlConnectorVer,
                           libPath + "/mysql-connector-j-" + mysqlConnectorVer + ".jar")
                .writeInto(POM_FILE, POM_BEGIN, POM_END);
    }

    /**
     * Create Kiss.jar.  This is a JAR file that can be used in other apps as a
     * utility library.
     */
    private static void jar(boolean unitTest) {
        libs();
        //  A directory of its own, emptied first: the exploded tree shared with the war and
        //  development builds holds classes that do not belong in the library.
        final String classes = BUILDDIR + "/jar-classes";
        final String jarFile = BUILDDIR + "/Kiss.jar";
        rmTree(classes);
        rm(jarFile);
        //  BuildUtils is part of the library and needs the jars the builder itself runs with.
        final LocalDependencies jarLibs = buildLocalDependencies();
        jarLibs.add(LIBS, "commons-compress-" + commonsCompressVer + ".jar");
        jarLibs.add(LIBS, "commons-io-" + commonsIoVer + ".jar");
        jarLibs.add(LIBS, "commons-lang3-" + commonsLang3Ver + ".jar");
        buildJava("src/main/core", classes, jarLibs, foreignLibs, null);
        copyRegex("src/main/core/org/kissweb/lisp", classes + "/org/kissweb/lisp", ".*\\.lisp", null, false);
        copy("src/main/core/log4j2.xml", classes);
        if (unitTest) {
            // Tests may reference precompiled classes — build those first so they
            // are on the classpath (and in the jar) when src/test/core compiles.
            buildJava("src/main/precompiled", classes, localLibs, foreignLibs, classes);
            buildJava("src/test/core", classes, localLibs, foreignLibs, classes);
        }
        createJar(classes, jarFile);
        //println("Kiss.jar has been created in the " + BUILDDIR + " directory");
    }

    /**
     * Build Kiss.jar<br><br>
     * This is a JAR file that can be used in other apps as a utility library.
     */
    public static void jar() {
        jar(false);
    }

    /**
     * Create an executable JAR that includes Kiss, Groovy, and the PostgreSQL driver.
     * It runs an arbitrary groovy file in the context of Kiss and PostgreSQL.
     * <br><br>
     * All that is needed is KissGP.jar
     * <br><br>
     * Usage:  java -jar KissGP.jar [groovy-file] [args]...
     * <br><br>
     * Other databases can be used also.  See the manual.
     */
    public static void KissGP() {
        final String name = "KissGP";
        final String workDir = BUILDDIR + "/" + name;
        final String jarName = workDir + ".jar";
        jar(false);
        rmTree(workDir);
        rm(jarName);
        unJar(workDir, BUILDDIR + "/Kiss.jar");
        unJar(workDir, "libs/" + postgresqlJar);
        rm(workDir + "/META-INF/MANIFEST.MF");
        unJar(workDir, "libs/" + groovyJar);
        createJar(workDir, jarName);
        rmTree(workDir);
    }

    /**
     * Build the system for unit testing. (KissUnitTest.jar)
     */
    public static void unitTests() {
        final String name = "KissUnitTest";
        final String workDir = BUILDDIR + "/" + name;
        final String jarName = workDir + ".jar";
        jar(true);
        rmTree(workDir);
        rm(jarName);
        // The optional Morendo rule engine (org.kissweb.rules), if the application has it.  It goes in
        // before Kiss.jar so that a file both jars carry (log4j2.xml) ends up as Kiss's.  Without the
        // jar the rule tests skip themselves.
        final java.io.File[] morendo = new java.io.File("libs").listFiles((dir, fname) -> fname.startsWith("morendo-core-") && fname.endsWith(".jar"));
        if (morendo != null && morendo.length > 0)
            unJar(workDir, morendo[0].getPath());

        unJar(workDir, BUILDDIR + "/Kiss.jar");
        unJar(workDir, "libs/" + postgresqlJar);

        // SQLite driver, so tests that need a throwaway database (the OAuth store, column metadata) can run.
        for (java.io.File sqlite : new java.io.File("libs").listFiles((dir, fname) -> fname.startsWith("sqlite-jdbc-") && fname.endsWith(".jar")))
            unJar(workDir, sqlite.getPath());

        // Kiss core (src/main/core) has depended on Log4j 2.x for logging (Cron, PDF, MCPServerBase,
        // RestServerBase, Crypto, ...) since well before unit tests existed for any of those classes.
        // Bundle it here so a test that touches any such class can actually initialize it - without
        // this, running KissUnitTest.jar throws NoClassDefFoundError on org.apache.logging.log4j.LogManager
        // the first time a test loads a core class with a static Logger field.
        unJar(workDir, "libs/log4j-api-2.26.1.jar");
        unJar(workDir, "libs/log4j-core-2.26.1.jar");

        // Several oauth/* classes under test implement/reference jakarta.servlet types (they are
        // normally run inside Tomcat, which provides this API) - bundle it here too so those classes
        // can be loaded standalone, outside a servlet container.
        unJar(workDir, "libs/jakarta.servlet-api-6.1.0.jar");

        // jUnit stuff
        unJar(workDir, "libs/junit-jupiter-engine-5.11.0.jar");
        unJar(workDir, "libs/junit-jupiter-api-5.11.0.jar");
        unJar(workDir, "libs/junit-jupiter-params-5.11.0.jar");
        unJar(workDir, "libs/junit-platform-console-1.11.0.jar");
        unJar(workDir, "libs/junit-platform-console-standalone-1.11.0.jar");

        unJar(workDir, "libs/" + groovyJar);
        rm(workDir + "/META-INF/MANIFEST.MF");
        writeToFile(workDir + "/META-INF/MANIFEST.MF", "Manifest-Version: 1.0\nMain-Class: org.junit.platform.console.ConsoleLauncher\nClass-Path: KissUnitTest.jar\n");
        createJar(workDir, jarName);
        rmTree(workDir);
    }

    /**
     * Build the system into explodedDir
     */
    public static void buildSystem() {
        libs();
        copyTree("src/main/frontend", explodedDir);
        writeToFile(explodedDir + "/META-INF/MANIFEST.MF", "Manifest-Version: 1.0\n");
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
        buildJava("src/main/core", explodedDir + "/WEB-INF/classes", localLibs, foreignLibs, null);
        // Precompiled must be built before the tests: unit tests may reference
        // precompiled classes, so those classes must already be on the classpath
        // when src/test/core is compiled.
        buildJava("src/main/precompiled", explodedDir + "/WEB-INF/classes", localLibs, foreignLibs, explodedDir + "/WEB-INF/classes");
        buildJava("src/test/core", explodedDir + "/WEB-INF/test-classes", localLibs, foreignLibs, explodedDir + "/WEB-INF/classes");
        rm(explodedDir + "/WEB-INF/lib/jakarta.servlet-api-4.0.1.jar");
        copyRegex("src/main/core/org/kissweb/lisp", explodedDir + "/WEB-INF/classes/org/kissweb/lisp", ".*\\.lisp", null, false);
        copy("src/main/core/log4j2.xml", explodedDir + "/WEB-INF/classes");
        copyForce("src/main/core/WEB-INF/web-unsafe.xml", explodedDir + "/WEB-INF/web.xml");
    }

    /**
     * Build the system and create the deployable WAR file.
     */
    public static void war() {
        buildSystem();
        stampVersion(explodedDir);
        copyForce("src/main/core/WEB-INF/web-secure.xml", explodedDir + "/WEB-INF/web.xml");
        createJar(explodedDir, BUILDDIR + "/Kiss.war");
        copyForce("src/main/core/WEB-INF/web-unsafe.xml", explodedDir + "/WEB-INF/web.xml");
        // Un-stamp the staged frontend files.  stampVersion() rewrote these in place
        // (production cache-busting); the WAR has already captured the stamped copies.
        // copyTree() in a later buildSystem() is mtime-incremental and would NOT overwrite
        // the newer stamped files with the older source, so without this restore a
        // subsequent 'develop' would silently run with production busting (stale ?ver,
        // double index.html load).  copyForce overwrites regardless of mtime.  Mirrors
        // the web.xml secure->jar->unsafe swap above.
        copyForce("src/main/frontend/index.html",   explodedDir + "/index.html");
        copyForce("src/main/frontend/SystemInfo.js", explodedDir + "/SystemInfo.js");
        //println("Kiss.war has been created in the " + BUILDDIR + " directory");
    }

    private static void deployWar() {
        copy(BUILDDIR + "/Kiss.war", "tomcat/webapps/ROOT.war");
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
    private static void removeDeployedWar() {
        rm("tomcat/webapps/ROOT.war");
    }

    /**
     * Unpack and install tomcat
     */
    public static void setupTomcat() {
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
     * 6. run the local tomcat frontend<br>
     */
    public static void develop() {
        Process proc;
        buildSystem();
        setupTomcat();
        removeDeployedWar();
        copyTree(BUILDDIR + "/exploded", "tomcat/webapps/ROOT");
        stampSameOriginBackend("tomcat/webapps/ROOT");
        if (isWindows)
            runWait(true, "tomcat\\bin\\debug.cmd");
        else
            runWait(true, "tomcat/bin/debug");
        proc = runBackground("java -jar SimpleWebServer.jar -d src/main/frontend -p " + frontendPort);
        println("***** SERVER IS RUNNING *****");
        println("Server log can be viewed at " + cwd() + "/tomcat/logs/catalina.out or via the view-log command");
        println("You can browse to http://localhost:" + frontendPort + "   (do not use port " + backendPort + ")");
        println("The app can also be debugged at port " + debugPort);
        println("hit any key to stop tomcat");
        readChar();
        shutdownTomcat();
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
    public static void startBackend() {
        buildSystem();
        setupTomcat();
        removeDeployedWar();
        copyTree(BUILDDIR + "/exploded", "tomcat/webapps/ROOT");
        stampSameOriginBackend("tomcat/webapps/ROOT");
        if (isWindows)
            runWait(true, "tomcat\\bin\\debug.cmd");
        else
            runWait(true, "tomcat/bin/debug");
        println("***** SERVER IS RUNNING *****");
        println("Server log can be viewed at " + cwd() + "/tomcat/logs/catalina.out or via the view-log command");
        println("The app can also be debugged at port " + debugPort);
        println("To stop the backend, type 'bld stop-backend'");
    }

    /**
     * Stop the backend development server
     */
    public static void stopBackend() {
        shutdownTomcat();
    }

    /**
     * Start the frontend development server.
     */
    public static void startFrontend() {
        runBackground("java -jar SimpleWebServer.jar -d src/main/frontend -p " + frontendPort);
        println("To stop the frontend, type 'bld stop-frontend'");
    }

    /**
     * Stop the front-end development server.
     */
    public static void stopFrontend() {
        stopFrontendServer();
    }

    /**
     * build the javdoc files
     */
    public static void javadoc() {
        libs();
        buildJavadoc("src/main/core", LIBS, BUILDDIR + "/javadoc", "JavaDocOverview.html");
    }

    /**
     * Remove:<br>
     * -- all files that were built<br><br>
     * Do not remove:<br>
     * -- the downloaded jar files, tomcat<br>
     * -- the IDE files
     */
    public static void clean() {
        rmTree(BUILDDIR);
        rmTree("build.work");  // used in the past
        rm("manual/Kiss.log");
        rm("manual/Kiss.aux");
        rm("manual/Kiss.toc");
    }

    /**
     * Remove:<br>
     * -- all files that were built<br>
     * -- the downloaded jar files, tomcat<br><br>
     * Do not remove:<br>
     * -- the IDE files
     */
    public static void realclean() {
        clean();
        rmRegex("src/main/frontend/lib", "jquery.*");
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
    public static void ideclean() {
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

    /**
     * Specify the jars used by the system but not included in the distribution.
     * These are the jars that are to be downloaded by the build system.
     *
     * @return
     */
    private static ForeignDependencies buildForeignDependencies() {
        final ForeignDependencies dep = new ForeignDependencies();
        dep.add(LIBS, "https://repo1.maven.org/maven2/com/mchange/c3p0/0.14.1/c3p0-0.14.1.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/apache/groovy/groovy/" + groovyVer + "/" + groovyJar);
        dep.add(LIBS, "https://repo1.maven.org/maven2/jakarta/servlet/jakarta.servlet-api/6.1.0/jakarta.servlet-api-6.1.0.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/apache/logging/log4j/log4j-core/2.26.1/log4j-core-2.26.1.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/apache/logging/log4j/log4j-api/2.26.1/log4j-api-2.26.1.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/com/mchange/mchange-commons-java/0.6.1/mchange-commons-java-0.6.1.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/com/microsoft/sqlserver/mssql-jdbc/13.6.0.jre11/mssql-jdbc-13.6.0.jre11.jar");
        // Oracle has removed these files from their public repository
        //dep.add(LIBS, "https://repo1.maven.org/maven2/mysql/mysql-connector-java/9.2.0/mysql-connector-java-9.2.0.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/com/oracle/ojdbc/ojdbc10/19.3.0.0/ojdbc10-19.3.0.0.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/postgresql/postgresql/" + postgresqlVer + "/" + postgresqlJar);
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/slf4j/slf4j-api/1.7.30/slf4j-api-1.7.30.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/slf4j/slf4j-simple/1.7.30/slf4j-simple-1.7.30.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/xerial/sqlite-jdbc/3.55.0.0/sqlite-jdbc-3.55.0.0.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/apache/pdfbox/pdfbox/3.0.5/pdfbox-3.0.5.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/apache/pdfbox/fontbox/3.0.5/fontbox-3.0.5.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/apache/pdfbox/pdfbox-io/3.0.5/pdfbox-io-3.0.5.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/com/drewnoakes/metadata-extractor/2.19.0/metadata-extractor-2.19.0.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/com/adobe/xmp/xmpcore/6.1.11/xmpcore-6.1.11.jar");
        // ag-grid appears to no longer be available through a CDN.  Therefore, I am simply including it with the Kiss distribution
        //dep.add("src/main/frontend/lib", "https://cdnjs.cloudflare.com/ajax/libs/ag-grid/25.1.0/ag-grid-community.noStyle.min.js");
        //dep.add("src/main/frontend/lib", "https://cdnjs.cloudflare.com/ajax/libs/ag-grid/25.1.0/styles/ag-grid.min.css");
        //dep.add("src/main/frontend/lib", "https://cdnjs.cloudflare.com/ajax/libs/ag-grid/25.1.0/styles/ag-theme-balham.min.css");

        // jUnit
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/junit/jupiter/junit-jupiter/5.11.0/junit-jupiter-5.11.0.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/junit/jupiter/junit-jupiter-params/5.11.0/junit-jupiter-params-5.11.0.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/junit/jupiter/junit-jupiter-api/5.11.0/junit-jupiter-api-5.11.0.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/junit/jupiter/junit-jupiter-engine/5.11.0/junit-jupiter-engine-5.11.0.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/apiguardian/apiguardian-api/1.1.2/apiguardian-api-1.1.2.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/junit/platform/junit-platform-console/1.11.0/junit-platform-console-1.11.0.jar");
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/junit/platform/junit-platform-console-standalone/1.11.0/junit-platform-console-standalone-1.11.0.jar");
        return dep;
    }

    /**
     * This specifies the jar files used by the system that are included in the distribution.
     * (All are open-source but exist in other projects.)
     *
     * @return
     */
    private static LocalDependencies buildLocalDependencies() {
        final LocalDependencies dep = new LocalDependencies();
        dep.add(LIBS, "abcl.jar");
        return dep;
    }

}
