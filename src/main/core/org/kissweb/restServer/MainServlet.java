package org.kissweb.restServer;

import com.mchange.v2.c3p0.ComboPooledDataSource;
import org.apache.logging.log4j.Level;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.apache.logging.log4j.core.config.Configurator;
import org.kissweb.Cron;
import org.kissweb.IniFile;
import org.kissweb.database.Connection;
import org.kissweb.database.DbConnectionSettings;

import jakarta.servlet.ServletContextEvent;
import jakarta.servlet.ServletOutputStream;
import jakarta.servlet.annotation.MultipartConfig;
import jakarta.servlet.annotation.WebServlet;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import java.beans.PropertyVetoException;
import java.io.File;
import java.io.IOException;
import java.sql.SQLException;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Hashtable;
import java.util.Set;
import java.util.function.IntSupplier;


/**
 * Author: Blake McBride
 * Date: 5/4/18
 *
 * This is the main entry point for asynchronous server requests used by Kiss.
 */
@WebServlet(urlPatterns="/rest", asyncSupported = true)
@MultipartConfig
public class MainServlet extends HttpServlet {

    /**
     * Creates a new MainServlet instance.
     * This servlet handles asynchronous REST requests for the Kiss framework.
     */
    public MainServlet() {
        super();
    }

    private static final Logger logger = LogManager.getLogger(MainServlet.class);
    private static String databaseName;              // database name, set by application.ini
    private static String databaseSchema;            // database schema, set by application.ini
    private static String applicationPath;           // where the application files are
    private static String rootPath;                  // the root of the entire application
    private static boolean underIDE = false;
    private static ComboPooledDataSource cpds;
    private static String resolvedHost;              // host actually used, for the failure banner
    private static Integer resolvedPort;             // port actually used, for the failure banner
    private static boolean hasDatabase;              // determined by application.ini
    private static Cron cron;
    private static final Set<String> allowedWithoutAuthentication = new HashSet<>();
    private static final String bootId = java.util.UUID.randomUUID().toString();  // unique per server start
    private static final Hashtable<String,Object> environment = new Hashtable<>();  // general application-specific values
    /** True if running on Linux. */
    public static boolean isLinux = false;
    /** True if running on macOS. */
    public static boolean isMacOS = false;
    /** True if running on Windows. */
    public static boolean isWindows = false;
    /** True if running on SunOS (also includes Solaris and OpenIndiana). */
    public static boolean isSunOS = false;
    /** True if running on Haiku OS. */
    public static boolean isHaiku = false;
    /** True if running on FreeBSD. */
    public static boolean isFreeBSD;

    /** The queue manager for handling asynchronous operations. */
    private QueueManager queueManager;

    /**
     * Returns <code>true</code> if in development mode.  Returns <code>false</code> if in production.
     *
     * @return true if in development mode, false if in production
     */
    public static boolean isUnderIDE() {
        return underIDE;
    }

    @Override
    protected void doPost(HttpServletRequest request, HttpServletResponse response) throws IOException {
        if (queueManager == null) {
            Integer maxWorkerThreads = getEnvironmentInt("MaxWorkerThreads");
            queueManager = new org.kissweb.restServer.QueueManager(maxWorkerThreads);
        }
        ServletOutputStream out = response.getOutputStream();

        queueManager.add(request, response, out);
    }

    /**
     * Return the root of the application back-end source code.
     * This takes into account where the source code is.
     *
     * @return the application path
     */
    public static String getApplicationPath() {
        return applicationPath;
    }

    /**
     * Get the root path of the entire application.
     *
     * @return the root path
     */
    public static String getRootPath() {
        return rootPath;
    }

    /**
     * Manually set root path if needed.
     * This is needed when Kiss is not used to process the REST services.
     * This rootPath is used by the reporting facility.
     *
     * @param path the root path to set
     */
    public static void setRootPath(String path) {
        rootPath = path;
    }

    /**
     * Set the application path when it is determined outside of Kiss.
     * This is needed when an application is using the Kiss library but not its REST server.
     *
     * @param path the application path to set
     */
    public static void setApplicationPath(String path) {
        applicationPath = path;
    }

    /**
     * This is a very important method.  It tells the difference between running in some sort of development
     * environment or a production environment.  If running in a production environment, you want to get the
     * source files that came with the distribution.  However, if you're in a development environment, you want to get
     * the development source files so that you can develop while the system is running.
     * <br><br>
     * This method sets the <code>rootPath</code> and <code>applicationPath</code>.  <code>rootPath</code> is the root
     * of the application.  <code>applicationPath</code> is the root of the application files.
     *
     * @param _rootPath the root path to set
     */
    static void setApplicationPathInternal(String _rootPath) {
        Level level = logger.getLevel();
        Configurator.setLevel(logger, Level.ALL);
        rootPath = _rootPath;
        logger.info("* * * Root path = " + rootPath);
        applicationPath = System.getenv("KISS_ROOT");
        if (applicationPath == null || applicationPath.isEmpty()) {
            if ((new File(rootPath + "../../../src/main/backend/" + "KissInit.groovy")).exists()) {
                applicationPath = rootPath + "../../../src/main/backend/";
                underIDE = true;
            } else if ((new File(rootPath + "../../src/main/backend/" + "KissInit.groovy")).exists()) {
                applicationPath = rootPath + "../../src/main/backend/";
                underIDE = true;
            } else if ((new File(rootPath + "../../../../src/main/backend/" + "KissInit.groovy")).exists()) {
                applicationPath = rootPath + "../../../../src/main/backend/";
                underIDE = true;
            } else {
                applicationPath = rootPath + (rootPath.endsWith("/") ? "" : "/") + "WEB-INF/backend/";
                underIDE = false;
            }
        } else {
            underIDE = true;
            applicationPath = applicationPath.replaceAll("\\\\", "/");
            applicationPath = applicationPath + (applicationPath.endsWith("/") ? "" : "/") + "src/main/backend/";
        }
        try {
            applicationPath = (new File(applicationPath)).getCanonicalPath() + "/";
        } catch (IOException e) {
            // ignore
        }
        logger.info(underIDE ? "* * * Is running with source" : "* * * Is not running with source");
        logger.info("* * * Application path set to " + applicationPath);
        Configurator.setLevel(logger, level);
    }

    /**
     * Initialize the system.
     *
     * @see StartupListener#contextInitialized(ServletContextEvent)
     */
    static void initializeSystem(String path) {
        Level level = logger.getLevel();
        Configurator.setLevel(logger, Level.ALL);
        final String osName = System.getProperty("os.name");
        isLinux = osName.startsWith("Linux");
        isMacOS = osName.startsWith("Mac OS X");
        isWindows = osName.startsWith("Windows");
        isSunOS = osName.startsWith("SunOS");  // includes OpenIndiana and Solaris
        isHaiku = osName.startsWith("Haiku");
        isFreeBSD = osName.startsWith("FreeBSD");
        setApplicationPathInternal(path);
        ProcessServlet.ExecutionReturn res = (new GroovyService()).internalGroovy(null, "KissInit", "init");
        String databaseType = (String) environment.get("DatabaseType");
        databaseName = (String) environment.get("DatabaseName");
        databaseSchema = (String) environment.get("DatabaseSchema");
        Integer userInactiveSeconds = getEnvironmentInt("UserInactiveSeconds");
        if (userInactiveSeconds != null)
            UserCache.setInactiveUserMaxSeconds(userInactiveSeconds);
        if (res == ProcessServlet.ExecutionReturn.Success) {
            hasDatabase = databaseType != null  &&  !databaseType.isEmpty()  &&  databaseName != null  &&  !databaseName.isEmpty();
            if (!hasDatabase  &&  databaseType != null  &&  databaseType.trim().equalsIgnoreCase("postgresql"))
                hasDatabase = databaseNameFromPasswordFile();
            if (hasDatabase) {
                try {
                    makeDatabaseConnection();
                } catch (PropertyVetoException | SQLException | ClassNotFoundException e) {
                    logger.error(e);
                    databaseConnectionFatal(e);
                    throw new RuntimeException("Initialization failed", e);
                }
                logger.info("* * * Database " + databaseName + " opened successfully");
            }
            else {
                String requireAuth = (String) environment.get("RequireAuthentication");
                if ("true".equalsIgnoreCase(requireAuth))
                    logger.info("* * * No database configured; authentication required via RequireAuthentication setting");
                else
                    logger.info("* * * No database configured; bypassing login requirements");
            }
        } else
            logger.error("* * * Error executing KissInit.groovy");

        Connection db = MainServlet.openNewConnection();
        (new GroovyService()).internalGroovy(null, "KissInit", "init2", db);
        MainServlet.closeConnection(db);

        try {
            cron = new Cron(MainServlet.getApplicationPath() + "CronTasks/crontab",
                    MainServlet::openNewConnection,
                    MainServlet::success,
                    MainServlet::failure);
        } catch (IOException e) {
            logger.error(e);
        }

        Configurator.setLevel(logger, level);
    }

    /**
     * A database is configured but cannot be reached at startup.  Nothing in the
     * application can work in this state, so this logs an unmistakable banner
     * naming the database and the underlying error.  The caller then throws,
     * which aborts this web application's deployment; the servlet container
     * itself is left running so other applications it hosts are unaffected.
     */
    private static void databaseConnectionFatal(Exception e) {
        String host = resolvedHost != null ? resolvedHost : (String) environment.get("DatabaseHost");
        Integer port = resolvedPort != null ? resolvedPort : getEnvironmentInt("DatabasePort");
        String msg = "\n" +
                "**********************************************************************\n" +
                "*  FATAL: cannot connect to the configured database.\n" +
                "*\n" +
                "*      " + e.getMessage() + "\n" +
                "*\n" +
                "*      Database: " + host + (port == null ? "" : ":" + port) + ":" + databaseName + "\n" +
                "*\n" +
                "*  The application cannot run without its configured database.\n" +
                "*  Verify that the database server is running, that the database\n" +
                "*  exists, and that the Database* settings in application.ini are\n" +
                "*  correct; then restart.\n" +
                "*\n" +
                "*  THIS APPLICATION HAS BEEN DISABLED.  The servlet container\n" +
                "*  itself has been left running.\n" +
                "**********************************************************************";
        logger.fatal(msg);
    }

    /**
     * Returns a new connection to the database if one is configured.
     * If you explicitly open a new connection with this method you must explicitly close it via the closeConnection method.
     * <br><br>
     * Each thread (e.g., web service, cron job) must open its own connection to the database. Otherwise, the SQL operations in
     * one thread will interfere with the SQL operations in another thread. Kiss automatically handles this for web services and cron jobs.
     * However, if you start additional threads that need to access the database, you must open a new connection for each thread.
     * <br><br>
     * It is critical that any thread that opens a new connection must be sure to explicitly close that connection upon exit.
     *
     * @return a new connection to the database if one is configured, otherwise null.
     * @see #closeConnection(Connection db, boolean success)
     */
    public static Connection openNewConnection() {
        if (!hasDatabase)
            return null;
        Connection db = null;
        try {
            java.sql.Connection c = MainServlet.getCpds().getConnection();
            c.setAutoCommit(false);
            db = new Connection(c);
            if (databaseSchema != null  &&  !databaseSchema.isEmpty())
                db.setSchema(databaseSchema);
        } catch (SQLException e) {
            logger.error(e);
        }
        return db;
    }

    /** Application-registered hook that prepares each request's database connection (see {@link RequestConnectionPreparer}). */
    private static RequestConnectionPreparer requestConnectionPreparer;

    /**
     * Register an application hook that prepares the per-request database connection
     * after authentication and before the web service method executes, and clears
     * per-request connection state when the connection is closed.  Typically called
     * from <code>KissInit.groovy</code>.  See {@link RequestConnectionPreparer} for
     * the contract and the multi-tenant use case.
     *
     * @param preparer the hook, or null to remove a previously registered hook
     */
    public static void setRequestConnectionPreparer(RequestConnectionPreparer preparer) {
        requestConnectionPreparer = preparer;
    }

    /**
     * Get the registered request-connection preparer.
     *
     * @return the registered hook, or null when none is registered
     */
    public static RequestConnectionPreparer getRequestConnectionPreparer() {
        return requestConnectionPreparer;
    }

    /** Application-registered hook that authorizes each request (see {@link RequestAuthorizer}). */
    private static RequestAuthorizer requestAuthorizer;

    /**
     * Register an application hook that decides whether a caller may invoke a given
     * web service method.  Called after authentication and before the method runs;
     * throwing refuses the request.  Typically called from <code>KissInit.groovy</code>.
     * See {@link RequestAuthorizer} for the contract.
     *
     * @param authorizer the hook, or null to remove a previously registered hook
     */
    public static void setRequestAuthorizer(RequestAuthorizer authorizer) {
        requestAuthorizer = authorizer;
    }

    /**
     * Get the registered request authorizer.
     *
     * @return the registered hook, or null when none is registered
     */
    public static RequestAuthorizer getRequestAuthorizer() {
        return requestAuthorizer;
    }

    private static void releaseRequestConnection(Connection db) {
        if (requestConnectionPreparer != null  &&  db != null  &&  db.isOpen()) {
            try {
                requestConnectionPreparer.release(db);
            } catch (Exception e) {
                logger.error("RequestConnectionPreparer.release failed", e);
            }
        }
    }

    /**
     * Closes a connection to the database opened with openNewConnection.
     * Commits or rolls back the transaction according to the success parameter.
     * @param db the Connection instance to close
     * @see #openNewConnection()
     * @see #closeConnection(Connection db, boolean success)
     */
    public static void closeConnection(Connection db) {
        releaseRequestConnection(db);
        if (db != null &&  db.isOpen()) {
            java.sql.Connection sconn = null;
            try {
                sconn = db.getSQLConnection();
                db.close();
            } catch (SQLException e) {
                logger.error(e);
            }
            try {
                if (sconn != null)
                    sconn.close();
            } catch (SQLException e) {
                logger.error(e);
            }
        }
    }

    /**
     * Closes a connection to the database opened with openNewConnection.
     * Commits or rolls back the transaction according to the success parameter.
     * @param db the Connection instance to close
     * @param success if true, any changes made to the database are committed; otherwise, the transaction is rolled back
     * @see #openNewConnection()
     * @see #closeConnection(Connection db)
     */
    public static void closeConnection(Connection db, boolean success) {
        releaseRequestConnection(db);
        boolean doClose = true;
        try {
            if (db != null && db.isOpen()) {
                if (success)
                    db.commit();
                else
                    db.rollback();
            } else
                doClose = false;
        } catch (SQLException ex) {
            logger.error("Commit/rollback failed – continuing to close.", ex);
        } finally {
            if (doClose)
                closeConnection(db);
        }
    }

    /**
     * Reads an INI file and loads values from a specified section into the environment.
     *
     * @param file   the name of the file to read
     * @param section the section of the INI file to read
     * @throws IOException if an I/O error occurs while reading the file
     */
    public static void readIniFile(String file, String section) throws IOException {
        IniFile ini = IniFile.load(file);
        if (ini == null)
            return;
        HashMap<String,String> map = ini.getSection(section);
        if (map != null)
            for (String key : map.keySet())
                environment.put(key, map.get(key));
    }

    private static void success(Object p) {
        closeConnection((Connection) p, true);
    }

    private static void failure(Object p) {
        closeConnection((Connection) p, false);
    }


    /**
     * Cancels the cron daemon.
     * <br><br>
     * Cron jobs scheduled after this call will not run.
     * <br><br>
     * Has no effect if cron daemon is not running.
     */
    static void stopCron() {
        cron.cancel();
    }

    /**
     * Retrieves an environment variable by its key and converts it to an Integer.
     * <br><br>
     * If the environment variable is not found or is empty, returns null.
     *
     * @param s the key of the environment variable to retrieve
     * @return the Integer value of the environment variable, or null if the variable
     *         is not found or is empty
     */
    public static Integer getEnvironmentInt(String s) {
        String val = (String) environment.get(s);
        if (val == null || val.trim().isEmpty())
            return null;
        return Integer.valueOf(val.trim());
    }

    /**
     * A PostgreSQL DatabaseType with no DatabaseName: sees whether the PostgreSQL password file supplies the
     * database.  When it does not, the application runs without a database, as it always has.
     */
    private static boolean databaseNameFromPasswordFile() {
        try {
            DbConnectionSettings s = DbConnectionSettings.resolve("postgresql",
                    (String) environment.get("DatabaseHost"),
                    (String) environment.get("DatabasePort"),
                    null,
                    (String) environment.get("DatabaseUser"),
                    (String) environment.get("DatabasePassword"));
            if (s.database == null)
                return false;
            databaseName = s.database;
            return true;
        } catch (SQLException e) {
            return false;
        }
    }

    private static void makeDatabaseConnection() throws PropertyVetoException, SQLException, ClassNotFoundException {
        Level level = logger.getLevel();
        Configurator.setLevel(logger, Level.ALL);
        if (!hasDatabase) {
            logger.info("* * * No database configured; bypassing login requirements");
            return;
        }
        if (cpds == null) {
            // For PostgreSQL, anything application.ini leaves out (and the password) may come from the
            // PostgreSQL password file (~/.pgpass); every other database type is used exactly as stated.
            DbConnectionSettings settings = DbConnectionSettings.resolve(
                    (String) environment.get("DatabaseType"),
                    (String) environment.get("DatabaseHost"),
                    (String) environment.get("DatabasePort"),
                    databaseName,
                    (String) environment.get("DatabaseUser"),
                    (String) environment.get("DatabasePassword"));
            String host = settings.host;
            Integer port = settings.port;
            String user = settings.user;
            if (settings.database != null)
                databaseName = settings.database;
            resolvedHost = host;
            resolvedPort = port;
            if (port == null)
                logger.info("* * * Attempting to connect to database " + host + ":" + databaseName + ":" + user);
            else
                logger.info("* * * Attempting to connect to database " + host + ":" + port + ":" + databaseName + ":" + user);

            Connection.ConnectionType connectionType = null;
            String val = (String) environment.get("DatabaseType");
            if (val != null)
                switch (val.toLowerCase()) {
                    case "mysql":
                        connectionType = Connection.ConnectionType.MySQL;
                        break;
                    case "sqlite":
                        connectionType = Connection.ConnectionType.SQLite;
                        break;
                    case "postgresql":
                        connectionType = Connection.ConnectionType.PostgreSQL;
                        break;
                    case "mssql":
                        connectionType = Connection.ConnectionType.MicrosoftServer;
                        break;
                    case "oracle":
                        connectionType = Connection.ConnectionType.Oracle;
                        break;
                }

            if ((isSunOS || isHaiku) &&  connectionType == Connection.ConnectionType.SQLite)
                connectionType = null;  // not supported on these platforms

            if (connectionType == Connection.ConnectionType.SQLite  &&  databaseName != null  &&  !databaseName.isEmpty() &&  databaseName.charAt(0) != '/')
                databaseName = applicationPath + databaseName;
            String cstr = Connection.makeConnectionString(connectionType, host, port, databaseName, settings.urlUser(), settings.urlPassword());
            String connectionParameters = (String) environment.get("DatabaseConnectionParameters");
            if (connectionParameters != null)
                cstr += connectionParameters;
            Connection con;
            try {
                con = new Connection(connectionType, cstr);
            } catch (Exception e) {
                logger.error("* * * Database connection failed (see backend/KissInit.groovy) " + e.getMessage());
                throw e;
            }
            con.close();
            logger.info("* * * Database connection succeeded");

            cpds = new ComboPooledDataSource();

            cpds.setJdbcUrl(cstr);

            cpds.setDriverClass(Connection.getDriverName(connectionType));

            //
            // Connection pool sizing.  All four values can be overridden in
            // application.ini.
            //
            // These are derived from MaxWorkerThreads rather than from the CPU
            // count, because the number of worker threads is what actually
            // bounds how many connections can be held at once: QueueManager runs
            // a fixed thread pool of that size, and each in-flight service holds
            // exactly one connection for its duration.  A pool larger than that
            // contains connections no request can ever check out.
            //
            // Sizing from CPU count is doubly wrong.  It over-provisions badly
            // on a many-core machine -- on 32 cores the previous formula asked
            // for 128 connections and pre-opened 64 -- and it derives a limit on
            // a SHARED resource (the database server's max_connections) from a
            // property of one client.  Two applications each sizing themselves
            // that way will happily sum past the server's limit without either
            // knowing the other exists.
            //
            // minPoolSize is 1, not the worker count: it is a permanent floor,
            // held open even while the application is completely idle.  The pool
            // grows on demand and shrinks back after maxIdleTime, so a low
            // minimum costs one connect on the first request after a quiet
            // period and nothing else.
            //
            int workers = getEnvironmentInt("MaxWorkerThreads", 30);
            int minPoolSize = getEnvironmentInt("DatabaseMinPoolSize", 1);
            int initialPoolSize = getEnvironmentInt("DatabaseInitialPoolSize", minPoolSize);
            // Effective precedence, highest first:
            //   1. DatabaseMaxPoolSize  -- application.ini setting
            //   2. db.maxPoolSize       -- JVM system property (see defaultMaxPoolSize())
            //   3. MaxWorkerThreads + 5 -- the calculated default (see defaultMaxPoolSize())
            // The ini value is read first so defaultMaxPoolSize() -- and the
            // db.maxPoolSize property it reads -- is only evaluated when
            // DatabaseMaxPoolSize is absent or unparseable, not on every startup.
            Object maxPoolSizeIniValue = environment.get("DatabaseMaxPoolSize");
            int maxPoolSize = maxPoolSizeIniValue == null
                    ? defaultMaxPoolSize()
                    : parseIntOrWarn("DatabaseMaxPoolSize", maxPoolSizeIniValue.toString(), MainServlet::defaultMaxPoolSize);
            // Small steps: the pool should follow demand, not leap ahead of it.
            int acquireIncrement = getEnvironmentInt("DatabaseAcquireIncrement", 2);

            if (initialPoolSize < minPoolSize)
                initialPoolSize = minPoolSize;
            if (maxPoolSize < minPoolSize)
                maxPoolSize = minPoolSize;
            
            cpds.setMinPoolSize(minPoolSize);
            cpds.setInitialPoolSize(initialPoolSize);
            cpds.setMaxPoolSize(maxPoolSize);
            cpds.setAcquireIncrement(acquireIncrement);
            
            // Performance tuning settings
            cpds.setCheckoutTimeout(getEnvironmentInt("DatabaseCheckoutTimeout", 10_000));
            cpds.setMaxStatements(getEnvironmentInt("DatabaseMaxStatements", 360)); // Increased for better performance
            cpds.setMaxStatementsPerConnection(getEnvironmentInt("DatabaseMaxStatementsPerConnection", 20));
            
            // Connection validation settings
            cpds.setIdleConnectionTestPeriod(getEnvironmentInt("DatabaseIdleTestPeriod", 300)); // Test idle connections every 5 minutes
            cpds.setMaxIdleTime(getEnvironmentInt("DatabaseMaxIdleTime", 1800)); // Remove idle connections after 30 minutes
            cpds.setTestConnectionOnCheckout(getEnvironmentBoolean("DatabaseTestOnCheckout", false));
            cpds.setTestConnectionOnCheckin(getEnvironmentBoolean("DatabaseTestOnCheckin", true));
            
            // Helper threads for pool management
            cpds.setNumHelperThreads(getEnvironmentInt("DatabaseHelperThreads", Math.min(10, Runtime.getRuntime().availableProcessors())));
            
            // Debug settings - disabled in production for performance
            cpds.setUnreturnedConnectionTimeout(getEnvironmentInt("DatabaseUnreturnedTimeout", 60));
            cpds.setDebugUnreturnedConnectionStackTraces(getEnvironmentBoolean("DatabaseDebugStackTraces", isUnderIDE()));
            
            logger.info("C3P0 pool configured (worker threads=" + workers + "): min=" + minPoolSize
                    + ", initial=" + initialPoolSize + ", max=" + maxPoolSize
                    + ", increment=" + acquireIncrement);

            //  Advisory only, and it doubles as proof that the pool itself works
            //  before any request depends on it.
            try (java.sql.Connection probe = cpds.getConnection()) {
                warnIfPoolIsLargeShareOfServer(probe, connectionType, maxPoolSize);
            } catch (SQLException e) {
                logger.debug("could not obtain a pool connection for the startup check: " + e.getMessage());
            }
        }
        Configurator.setLevel(logger, level);
    }

    /**
     * The default maximum pool size, used when DatabaseMaxPoolSize is absent
     * or unparseable in application.ini (see that call site for the full
     * three-level override precedence).
     * <br><br>
     * Derived from MaxWorkerThreads, which is the real ceiling on simultaneous
     * checkouts, plus a small allowance for connections taken outside the
     * request path -- cron tasks and explicit openNewConnection() callers.
     * <br><br>
     * Overridable with the db.maxPoolSize system property.  A malformed
     * db.maxPoolSize logs a WARN naming the property and the rejected value,
     * and falls back to the calculated default rather than preventing
     * startup.
     *
     * @return the default maximum pool size
     */
    private static int defaultMaxPoolSize() {
        int workers = getEnvironmentInt("MaxWorkerThreads", 30);
        int calculated = workers + 5;
        int fallback = Math.max(5, calculated);
        String prop = System.getProperty("db.maxPoolSize");
        if (prop == null)
            return fallback;
        return parseIntOrWarn("db.maxPoolSize", prop, fallback);
    }

    /**
     * Warn when this application's pool is a large share of what the database
     * server can serve in total.
     * <br><br>
     * No per-application sizing formula can prevent several applications from
     * collectively exhausting a shared server, because each sizes itself in
     * isolation.  What the framework can do is notice at startup and say so --
     * turning "some other application mysteriously cannot connect at 3am" into
     * one line in the log on the day the configuration was set.
     *
     * @param con a live connection to the database
     * @param type the database vendor in use
     * @param maxPoolSize this application's configured maximum
     */
    private static void warnIfPoolIsLargeShareOfServer(java.sql.Connection con,
                                                       Connection.ConnectionType type,
                                                       int maxPoolSize) {
        try {
            //  PostgreSQL only.  Other vendors express their limits differently
            //  and a wrong warning is worse than none.
            if (type != Connection.ConnectionType.PostgreSQL)
                return;
            try (java.sql.Statement st = con.createStatement();
                 java.sql.ResultSet rs = st.executeQuery("show max_connections")) {
                if (!rs.next())
                    return;
                int serverMax = Integer.parseInt(rs.getString(1).trim());
                if (serverMax <= 0)
                    return;
                int percent = (maxPoolSize * 100) / serverMax;
                if (percent >= 25) {
                    logger.warn("DatabaseMaxPoolSize (" + maxPoolSize + ") is " + percent
                            + "% of this database server's max_connections (" + serverMax + "). "
                            + "If other applications share this server they may be unable to connect. "
                            + "Lower DatabaseMaxPoolSize in application.ini, or raise max_connections.");
                }
            }
        } catch (Exception e) {
            //  Purely advisory.  A server that will not answer the question must
            //  never prevent the application from starting.
            logger.debug("could not check the server's max_connections: " + e.getMessage());
        }
    }
    
    private static int getEnvironmentInt(String key, int defaultValue) {
        Object val = environment.get(key);
        if (val == null)
            return defaultValue;
        return parseIntOrWarn(key, val.toString(), defaultValue);
    }

    /**
     * Parses val as an integer.  If it cannot be parsed, logs a WARN naming
     * key and the rejected value and returns the fallback supplied by
     * defaultSupplier -- which is only invoked when the parse actually
     * fails, so a fallback that is itself expensive (or reads other
     * configuration) is not computed on the common, successfully-parsed
     * path.
     */
    private static int parseIntOrWarn(String key, String val, IntSupplier defaultSupplier) {
        try {
            return Integer.parseInt(val);
        } catch (NumberFormatException e) {
            logger.warn("Invalid integer value for " + key + ": " + val);
            return defaultSupplier.getAsInt();
        }
    }

    private static int parseIntOrWarn(String key, String val, int defaultValue) {
        return parseIntOrWarn(key, val, () -> defaultValue);
    }
    
    private static boolean getEnvironmentBoolean(String key, boolean defaultValue) {
        Object val = environment.get(key);
        if (val == null)
            return defaultValue;
        String str = val.toString().toLowerCase();
        return "true".equals(str) || "yes".equals(str) || "1".equals(str);
    }

    static String getDynamicClassPath() {
        return "";
    }

    /**
     * Set the database type.
     * This has been replaced with the application.ini file.
     * @param connectionType the database type
     */
    @Deprecated
    public static void setConnectionType(Connection.ConnectionType connectionType) {
        if (connectionType == Connection.ConnectionType.MySQL)
            environment.put("DatabaseType", "mysql");
        else if (connectionType == Connection.ConnectionType.SQLite)
            environment.put("DatabaseType", "sqlite");
        else if (connectionType == Connection.ConnectionType.PostgreSQL)
            environment.put("DatabaseType", "postgresql");
        else if (connectionType == Connection.ConnectionType.MicrosoftServer)
            environment.put("DatabaseType", "mssql");
        else if (connectionType == Connection.ConnectionType.Oracle)
            environment.put("DatabaseType", "oracle");
    }

    /**
     * Set the database host.
     * This has been replaced with the application.ini file.
     * @param hostp the database host
     */
    @Deprecated
    public static void setHost(String hostp) {
        environment.put("DatabaseHost", hostp);
    }

    /**
     * Set the database port.
     * This has been replaced with the application.ini file.
     * @param portp the database port
     */
    @Deprecated
    public static void setPort(int portp) {
        environment.put("DatabasePort", String.valueOf(portp));
    }

    /**
     * Set the database user.
     * This has been replaced with the application.ini file.
     * @param userp the database user
     */
    @Deprecated
    public static void setUser(String userp) {
        environment.put("DatabaseUser", userp);
    }

    /**
     * Set the database password.
     * This has been replaced with the application.ini file.
     * @param passwordp the database password
     */
    @Deprecated
    public static void setPassword(String passwordp) {
        environment.put("DatabasePassword", passwordp);
    }

    /**
     * Set the database name.
     * This has been replaced with the application.ini file.
     * @param databasep the database name
     * @deprecated
     */
    @Deprecated
    public static void setDatabase(String databasep) {
        environment.put("DatabaseName", databasep);
    }

    /**
     * Set the maximum number of worker threads.
     * This has been replaced with the application.ini file.
     * @param maxThreads the maximum number of worker threads
     */
    @Deprecated
    public static void setMaxWorkerThreads(int maxThreads) {
        environment.put("MaxWorkerThreads", String.valueOf(maxThreads));
    }

    /**
     * Checks if a database is configured.
     *
     * @return true if database is configured
     */
    public static boolean hasDatabase() {
        return hasDatabase;
    }

    /**
     * Checks if authentication is required.
     * Returns true if a SQL database is configured or if the RequireAuthentication
     * setting is enabled in application.ini.  This allows authentication to be
     * enforced even when no SQL database is configured (e.g., when using an
     * alternative data store for user management).
     *
     * @return true if authentication is required
     */
    public static boolean requiresAuthentication() {
        if (hasDatabase)
            return true;
        String requireAuth = (String) environment.get("RequireAuthentication");
        return "true".equalsIgnoreCase(requireAuth);
    }

    static ComboPooledDataSource getCpds() {
        return cpds;
    }

    /**
     * Be default, all web service methods are authenticated.
     * This method is used to declare specific rest service methods that should not be authenticated.
     * This allows specific web service methods to be executed prior to logging in.
     *
     * @param className the class name of the service
     * @param methodName the method name to allow without authentication
     */
    public static void allowWithoutAuthentication(String className, String methodName) {
        className = className.replaceAll("\\.", "/");
        allowedWithoutAuthentication.add(className + ":" + methodName);
    }

    static boolean shouldAllowWithoutAuthentication(String className, String methodName) {
        return allowedWithoutAuthentication.contains(className + ":" + methodName);
    }

    /**
     * A unique id generated once each time the server starts.  It is returned to the
     * front-end (as <code>_BootId</code>); the front-end records it and forces a re-login
     * when it changes, so a back-end restart invalidates persisted client sessions.
     *
     * @return the server boot id
     */
    public static String getBootId() {
        return bootId;
    }

    /**
     * Add an application-specific key / value pair.
     *
     * @param key the key for the environment variable
     * @param value the value to associate with the key
     *
     * @see #getEnvironment(String)
     */
    public static void putEnvironment(String key, Object value) {
        environment.put(key, value);
    }

    /**
     * Retrieve an application-specific value previously set with <code>putEnvironment</code>
     *
     * @param key the key to retrieve
     * @return the value associated with the key
     *
     * @see #putEnvironment(String, Object)
     */
    public static Object getEnvironment(String key) {
        return environment.get(key);
    }

    /**
     * Properly cleanup database resources on shutdown.
     * This method closes the C3P0 connection pool and deregisters JDBC drivers.
     */
    static void cleanupDatabaseResources() {
        // Close C3P0 connection pool
        if (cpds != null) {
            try {
                // First, soft reset the pool to start cleanup
                cpds.softResetAllUsers();
                
                // Close the pool
                cpds.close();
                logger.info("C3P0 connection pool closed successfully");
                
                // Give C3P0 time to clean up its threads
                // The "Resource Destroyer" thread needs time to complete
                try {
                    Thread.sleep(500);  // Wait 500ms for cleanup threads
                } catch (InterruptedException ie) {
                    Thread.currentThread().interrupt();
                }
                
            } catch (Exception e) {
                logger.error("Error closing C3P0 connection pool", e);
            }
            cpds = null;
        }

        // Deregister JDBC drivers to prevent memory leaks
        try {
            java.util.Enumeration<java.sql.Driver> drivers = java.sql.DriverManager.getDrivers();
            while (drivers.hasMoreElements()) {
                java.sql.Driver driver = drivers.nextElement();
                if (driver.getClass().getClassLoader() == MainServlet.class.getClassLoader()) {
                    try {
                        java.sql.DriverManager.deregisterDriver(driver);
                        logger.info("Deregistered JDBC driver: " + driver.getClass().getName());
                    } catch (java.sql.SQLException e) {
                        logger.error("Error deregistering driver " + driver.getClass().getName(), e);
                    }
                }
            }
        } catch (Exception e) {
            logger.error("Error deregistering JDBC drivers", e);
        }
        
        // Final cleanup delay to ensure all threads complete
        try {
            Thread.sleep(200);
        } catch (InterruptedException ie) {
            Thread.currentThread().interrupt();
        }
    }

    /**
     * Called by the servlet container when the servlet is being taken out of service.
     * This method properly shuts down the QueueManager thread pool to prevent memory leaks.
     */
    @Override
    public void destroy() {
        logger.info("MainServlet destroy() called - shutting down resources...");
        
        // Shutdown the QueueManager thread pool
        if (queueManager != null) {
            queueManager.shutdown();
            queueManager = null;
        }
        
        // Cleanup database resources
        cleanupDatabaseResources();
        
        logger.info("MainServlet destroy() completed");
        super.destroy();
    }

}
