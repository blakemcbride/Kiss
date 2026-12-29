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
 * The build system is made up of four classes as follows:
 *
 *     BuildUtils     -  the generic build utilities (usable outside Kiss)
 *     KissBuildUtils -  build procedures common to all Kiss-framework applications
 *     KissTasks      -  the tasks and dependencies common to all Kiss-framework applications
 *     Tasks          -  what is particular to one application
 *
 *    Public instance methods with no parameters are considered tasks.
 */

import org.kissweb.KissTasks;

import java.io.IOException;

import static org.kissweb.BuildUtils.*;

/**
 * The build tasks of this application.  The usual ones are inherited from KissTasks.
 * What is here is what is particular to Kiss itself: making its jar files.
 * <br><br>
 * The build system finds the names of the tasks through reflection.
 * It also does camelCase conversion.  So a task named abcDef may be evoked
 * as abc-def.
 * <br><br>
 * An application adds a task by adding a public method with no parameters, changes one by
 * overriding it, and lists its own libraries by overriding applicationDependencies.
 */
public class Tasks extends KissTasks {

    /**
     * The base of this application's development port block.  Give each Kiss
     * application a unique base and they can all run in development mode at
     * the same time without port clashes.
     */
    private static final int portBase = 8000;

    //  The oldest version of Java that Kiss.jar runs on.
    private static final int JAVA_RELEASE = 17;

    private static final String mysqlConnectorVer = "26.10.0";
    private static final String jqueryVer = "3.6.3";

    /**
     * Main entry point for the build system.
     *
     * @param args the arguments to the program
     * @throws Exception if the build system fails
     */
    public static void main(String[] args) throws Exception {
        new Tasks().run(args, portBase);
    }

    /**
     * Display a list of valid tasks.
     */
    @Override
    public void listTasks() {
        super.listTasks();
        println("Making Kiss itself:");
        println("jar                      build Kiss.jar and Kiss-sources.jar");
        println("kisscmd                  build a command-line executable jar file");
        println("KissGP                   + include Groovy, and the PostgreSQL driver");
        println("");
    }

    @Override
    protected void pomLocalJars(MavenDependencies pom, String libPath) {
        //  Shipped with the front end rather than downloaded, but described here so
        //  its version is visible to repository scanners along with everything else.
        pom.add("org.webjars.bower", "jquery", jqueryVer);
        super.pomLocalJars(pom, libPath);
        //  Oracle removes MySQL drivers from public downloads, so this one is not
        //  downloaded by the build and must be supplied by hand.
        pom.addSystem("mysql", "mysql-connector-j", mysqlConnectorVer,
                libPath + "/mysql-connector-j-" + mysqlConnectorVer + ".jar");
    }

    /**
     * Build Kiss.jar and Kiss-sources.jar.
     * <br><br>
     * Kiss.jar is all of Kiss that an application needs: the classes, and under META-INF/kiss the
     * front-end framework, the web.xml files, index.html and the knowledge base.  It can also be
     * used as a utility library.  Kiss-sources.jar is for debuggers.
     */
    public void jar() {
        libs();
        //  A directory of its own, emptied first: the exploded tree shared with the war and
        //  development builds holds classes that do not belong in the library.
        final String classes = BUILDDIR + "/jar-classes";
        final String kiss = classes + "/META-INF/kiss";
        final String jarFile = BUILDDIR + "/Kiss.jar";
        rmTree(classes);
        rm(jarFile);
        buildJava("src/main/core", classes, localLibs, foreignLibs, null, JAVA_RELEASE);
        rmRegex(classes, "Test(\\$.*)?\\.class");
        copyRegex("src/main/core/org/kissweb/lisp", classes + "/org/kissweb/lisp", ".*\\.lisp", null, false);
        copy("src/main/core/log4j2.xml", classes);
        //  Not under META-INF/resources, which Tomcat would serve to browsers.
        copyTree("src/main/frontend/kiss", kiss + "/frontend/kiss");
        copyTree("src/main/frontend/lib", kiss + "/frontend/lib");
        copy("src/main/frontend/index.html", kiss);
        copy("src/main/core/WEB-INF/web-secure.xml", kiss);
        copy("src/main/core/WEB-INF/web-unsafe.xml", kiss);
        copy("AI/KnowledgeBase.md", kiss);
        writeToFile(classes + "/META-INF/MANIFEST.MF", "Manifest-Version: 1.0\n"
                + "Kiss-Version: " + java.time.LocalDate.now() + "\n"
                + "Kiss-Commit: " + commit() + "\n");
        createJar(classes, jarFile);

        final String sources = BUILDDIR + "/jar-sources";
        final String sourcesJar = BUILDDIR + "/Kiss-sources.jar";
        rmTree(sources);
        rm(sourcesJar);
        copyTreeRegex("src/main/core/org", sources + "/org", ".*\\.(java|lisp)");
        createJar(sources, sourcesJar);
        rmTree(sources);
    }

    /**
     * The git commit being built, followed by "-dirty" if there are changes that are not committed.
     */
    private static String commit() {
        try {
            final Process p = new ProcessBuilder("git", "describe", "--always", "--dirty", "--exclude=*")
                    .redirectError(ProcessBuilder.Redirect.DISCARD).start();
            final String s = new String(p.getInputStream().readAllBytes()).trim();
            return s.isEmpty() ? "unknown" : s;
        } catch (IOException e) {
            return "unknown";   //  no git
        }
    }

    /**
     * This creates a command-line executable jar file that runs the org.kissweb.Main class.
     * You can put your custom code in the org.kissweb.Main class and build the runnable jar.
     * For a possible better solution, see the KissGP target.
     */
    public void kisscmd() {
        final String targetPath = BUILDDIR + "/cmdline";
        final String manifest = targetPath + "/META-INF/MANIFEST.MF";
        final String jarFile = BUILDDIR + "/kisscmd.jar";
        libs();

        unJarAllLibs(targetPath, localLibs, foreignLibs);
        rm(targetPath + "/module-info.class");  // of one of the jars; it would make this a module
        buildJava("src/main/core", targetPath, localLibs, foreignLibs, null);
        rmTree(targetPath + "/META-INF");
        createManifest(manifest, "org.kissweb.Main");
        createJar(targetPath, jarFile);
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
    public void KissGP() {
        final String name = "KissGP";
        final String workDir = BUILDDIR + "/" + name;
        final String jarName = workDir + ".jar";
        jar();
        rmTree(workDir);
        rm(jarName);
        unJar(workDir, BUILDDIR + "/Kiss.jar");
        unJar(workDir, "libs/" + postgresqlJar);
        rm(workDir + "/META-INF/MANIFEST.MF");
        rmTree(workDir + "/META-INF/kiss");
        unJar(workDir, "libs/" + groovyJar);
        createJar(workDir, jarName);
        rmTree(workDir);
    }
}
