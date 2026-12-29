/*
 *  Copyright (c) 2015 Blake McBride (blake@mcbridemail.com)
 *  All rights reserved.
 *
 *  Permission is hereby granted, free of charge, to any person obtaining
 *  a copy of this software and associated documentation files (the
 *  "Software"), to deal in the Software without restriction, including
 *  without limitation the rights to use, copy, modify, merge, publish,
 *  distribute, sublicense, and/or sell copies of the Software, and to
 *  permit persons to whom the Software is furnished to do so, subject to
 *  the following conditions:
 *
 *  1. Redistributions of source code must retain the above copyright
 *  notice, this list of conditions, and the following disclaimer.
 *
 *  2. Redistributions in binary form must reproduce the above copyright
 *  notice, this list of conditions and the following disclaimer in the
 *  documentation and/or other materials provided with the distribution.
 *
 *  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
 *  "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
 *  LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
 *  A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
 *  HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
 *  SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
 *  LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
 *  DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
 *  THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
 *  (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
 *  OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

package org.kissweb.database;

import org.kissweb.json.JSONArray;
import org.kissweb.json.JSONObject;
import org.kissweb.DateUtils;

import java.io.IOException;
import java.sql.*;
import java.time.*;
import java.util.*;
import java.util.Date;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.BiConsumer;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

/**
 *  This class represents a connection to an SQL database.
 * <br><br>
 *  Typically, one connection would be used for each thread in an application.  Operations on a connection
 *  are separate or isolated from all the other connections.
 *
 * @author Blake McBride
 *
 * @see Command
 * @see Cursor
 * @see Record
 *
 */
public class Connection implements AutoCloseable {

    private static final Logger logger = LogManager.getLogger(Connection.class);

    /**
     * The schema most recently set through {@link #setSchema(String)}, or null if none was set.
     * Used to re-assert the schema after a rollback (see {@link #reassertSchema()}).
     */
    private String desiredSchema;

    /** Enumeration of supported database types */
    public enum ConnectionType {
        /** PostgreSQL database */
        PostgreSQL, 
        /** Microsoft SQL Server database */
        MicrosoftServer, 
        /** MySQL database */
        MySQL, 
        /** Oracle database */
        Oracle, 
        /** SQLite database */
        SQLite
    }

    /** Cache of table names to auto-increment primary key column names.  Keyed by table name
     *  only, not by schema -- see the "Caching assumption" note on {@link #getPrimaryColumns(String)}. */
    private final ConcurrentHashMap<String, String> primaryColName = new ConcurrentHashMap<>();
    /** Cache of table names to primary key column names.  Keyed by table name only, not by
     *  schema -- see the "Caching assumption" note on {@link #getPrimaryColumns(String)}. */
    private final ConcurrentHashMap<String, List<String>> primaryColumns = new ConcurrentHashMap<>();
    /** Cache of table existence status */
    private final HashMap<String, Boolean> TableExistenceCache = new HashMap<>();
    /** Flag indicating if this connection was created externally */
    private boolean externalConnection = false;

    /** A function that gets called whenever a record is deleted */
    BiConsumer<String,Object> deleteCallback = null;

    /** The registered listeners, or null when there are none (the normal case). */
    List<ConnectionListener> listeners = null;

    /** The underlying JDBC connection */
    java.sql.Connection conn;
    /** Database metadata from the connection */
    DatabaseMetaData dmd;
    /** The type of database connection */
    private ConnectionType ctype;
    /** Cache of table and column information */
    private final HashMap<String,HashMap<String,ColumnInfo>> columnInfo = new HashMap<>();
    /** Schema graph */
    private SchemaGraph schemaGraph;

    /**
     * Create a Connection out of a pre-opened JDBC connection.
     * <br><br>
     * If a new instance of this class is created with this method, the JDBC connection passed in will not be closed
     * when this instance is closed.  Thus, if the connection was externally formed, it must be externally released.
     *
     * @param db the pre-opened JDBC connection to wrap
     *
     * @see Connection(ConnectionType, String, Integer, String, String, String)
     */
    public Connection(java.sql.Connection db) {
        this.conn = db;
        externalConnection = true;
        try {
            dmd = conn.getMetaData();
            switch (dmd.getDatabaseProductName()) {
                case "PostgreSQL":
                    ctype = ConnectionType.PostgreSQL;
                    break;
                case "Microsoft SQL Server":
                    ctype = ConnectionType.MicrosoftServer;
                    break;
                case "Oracle":
                    ctype = ConnectionType.Oracle;
                    break;
                case "MySQL":
                    ctype = ConnectionType.MySQL;
                    break;
                case "SQLite":
                    ctype = ConnectionType.SQLite;
                    break;
            }
        } catch (SQLException ignored) {
        }
    }

    /**
     * Create a connection string appropriate for the indicated database type.  This method is only used in special situations.
     *
     * @param type the database type
     * @param host (can use null for localhost)
     * @param port (use null for default)
     * @param dbname the database name
     * @param user (use null for integrated security)
     * @param pw the password
     * @return the formatted connection string
     *
     * @see Connection(ConnectionType, String, Integer, String, String, String)
     */
    public static String makeConnectionString(ConnectionType type, String host, Integer port, String dbname, String user, String pw) {
        String connectionString;

        if (host == null)
            host = "localhost";
        if (type == ConnectionType.PostgreSQL) {
            if (port == null)
                port = 5432;
            connectionString = "jdbc:postgresql://" + host + ":" + port + "/" + dbname + "?user=" + user + "&password=" + pw;
        } else if (type == ConnectionType.MicrosoftServer) {
            if (port == null)
                port = 1433;
            connectionString = "jdbc:sqlserver://" + host + ":" + port + ";databaseName=" + dbname + ";";
            if (user != null && !user.isEmpty())
                connectionString += "user=" + user + ";password=" + pw + ";";
            else
                connectionString += "integratedSecurity=true;";
        } else if (type == ConnectionType.MySQL) {
            if (port == null)
                port = 3306;
            connectionString = "jdbc:mysql://" + host + ":" + port + "/" + dbname + "?user=" + user + "&password=" + pw;
        } else if (type == ConnectionType.SQLite) {
            connectionString = "jdbc:sqlite:" + dbname;
            if (pw != null && !pw.isEmpty())
                connectionString += ";Password=" + pw + ";";
        } else if (type == ConnectionType.Oracle) {
            if (port == null)
                port = 1521;
            connectionString = "jdbc:oracle:thin:" + user + "/" + pw + "@//" + host + ":" + port + "/" + dbname;
        } else
            throw new UnsupportedOperationException();
        return connectionString;
    }

    /**
     * Return the name of the driver used for the specified database type.  This method is only used in special circumstances.
     *
     * @param type the database type
     * @return the JDBC driver class name for the specified database type
     *
     * @see Connection(ConnectionType, String, Integer, String, String, String)
     */
    public static String getDriverName(ConnectionType type) {
        String driver;
        if (type == ConnectionType.PostgreSQL)
            driver = "org.postgresql.Driver";
        else if (type == ConnectionType.MicrosoftServer)
            driver = "com.microsoft.sqlserver.jdbc.SQLServerDriver";
        else if (type == ConnectionType.MySQL)
            driver = "com.mysql.jdbc.Driver";
        else if (type == ConnectionType.SQLite)
            driver = "org.sqlite.JDBC";
        else if (type == ConnectionType.Oracle)
            driver = "oracle.jdbc.driver.OracleDriver";
        else
            throw new UnsupportedOperationException();
        return driver;
    }

    /**
     * Set the connection to be read-only.  This may be useful to prevent operations
     * from being committed to the database, but it is not a substitute for proper
     * database permissions.
     *
     * @throws SQLException if a database error occurs
     */
    public void setReadOnly() throws SQLException {
        conn.setReadOnly(true);
    }

    /**
     * Form a new connection to an SQL database.  This method is only used in special situations.
     * <br><br>
     * Auto commits are turned off thus always requiring commit() to complete a transaction.
     * However, KISS explicitly calls commit at the end of each web service (if it succeeds, and a rollback otherwise).
     *
     * @param type the database type
     * @param connectionString the JDBC connection string
     * @throws ClassNotFoundException if the JDBC driver class cannot be found
     * @throws SQLException if a database access error occurs
     *
     * @see Connection(ConnectionType, String, Integer, String, String, String)
     */
    public Connection(ConnectionType type, String connectionString) throws ClassNotFoundException, SQLException {
        String driver = getDriverName(type);
        Class.forName(driver);
        ctype = type;
        conn = DriverManager.getConnection(connectionString);
        conn.setAutoCommit(false);  // commits are always necessary and we can batch our reads
        dmd = conn.getMetaData();
    }

    /**
     * This is the main method of forming a new database connection.
     *
     * @param type the database type
     * @param host (null for localhost)
     * @param port (null for default)
     * @param dbname the database name
     * @param user the username
     * @param pw the password
     * @throws SQLException if a database access error occurs
     * @throws ClassNotFoundException if the JDBC driver class cannot be found
     *
     * @see Connection(ConnectionType, String, Integer, String, String, String)
     */
    public Connection(ConnectionType type, String host, Integer port, String dbname, String user, String pw) throws SQLException, ClassNotFoundException {
        this(type, makeConnectionString(type, host, port, dbname, user, pw));
        ctype = type;
        dmd = conn.getMetaData();
    }

    /**
     * This is the main method of forming a new database connection when Windows authentication is used.
     *
     * @param type the database type
     * @param host (null for localhost)
     * @param port (null for default)
     * @param dbname the database name
     * @throws SQLException if a database access error occurs
     * @throws ClassNotFoundException if the JDBC driver class cannot be found
     *
     * @see Connection(ConnectionType, String, Integer, String, String, String)
     */
    public Connection(ConnectionType type, String host, Integer port, String dbname) throws SQLException, ClassNotFoundException {
        this(type, makeConnectionString(type, host, port, dbname, null, null));
        ctype = type;
        dmd = conn.getMetaData();
    }

    /**
     * This method closes a connection.  It rarely needs to be called explicitly because it gets called
     * automatically when using the Java try-with-resource statement.
     *
     * @throws SQLException if a database access error occurs
     */
    @Override
    public void close() throws SQLException {
        if (conn != null) {
            if (!externalConnection)
                conn.close();
            conn = null;
        }
    }

    /**
     * Test to see if the database is open.
     *
     * @return true if connection is open and false otherwise
     */
    public boolean isOpen() {
        try {
            return conn != null  &&  !conn.isClosed();
        } catch (SQLException e) {
            return false;
        }
    }

    /**
     * Commit all the operations to the database since the last commit().
     * <br><br>
     * The system is always in a transaction.  There is no need to start one.
     * <br><br>
     * Updates to a database do not take effect until they are committed.  This method performs the commit.
     * When a commit occurs, all database changes done since the last commit are effectively written to the database.
     * If a commit does not occur, the updates will not occur.
     * <br><br>
     * After each commit, the underlying system automatically opens a new transaction.
     * <br><br>
     * Note that the KISS system does a commit at the end of each web service if the service completes.  However, if the
     * service fails (throws an exception) KISS does a rollback instead.
     *
     * @throws SQLException if a database access error occurs
     *
     * @see #rollback
     */
    public void commit() throws SQLException {
        conn.commit();
    }

    /**
     * Rollback, erase, or forget all the operations since the last commit.
     *
     * @throws SQLException if a database access error occurs
     *
     * @see #commit
     */
    public void rollback() throws SQLException {
        conn.rollback();
        reassertSchema();
        if (listeners != null)
            for (ConnectionListener listener : new ArrayList<>(listeners))
                listener.rolledBack(this);
    }

    /**
     * Registers a listener that is told when a {@link Record} read or created through this
     * connection is updated or deleted, and when the connection is rolled back.  Registering the
     * same listener twice has no effect.
     *
     * @param listener the listener to add
     * @see ConnectionListener
     * @see #removeListener(ConnectionListener)
     */
    public void addListener(ConnectionListener listener) {
        if (listener == null)
            return;
        if (listeners == null)
            listeners = new ArrayList<>();
        if (!listeners.contains(listener))
            listeners.add(listener);
    }

    /**
     * Removes a listener registered with {@link #addListener(ConnectionListener)}.  Removing one
     * that is not registered has no effect.
     *
     * @param listener the listener to remove
     */
    public void removeListener(ConnectionListener listener) {
        if (listeners != null) {
            listeners.remove(listener);
            if (listeners.isEmpty())
                listeners = null;
        }
    }

    /**
     * Tells the listeners that a record was updated.  Called by {@link Record#update()} only when
     * there are listeners.
     */
    void notifyUpdated(Record rec, List<String> changedColumns) {
        for (ConnectionListener listener : new ArrayList<>(listeners))
            listener.recordUpdated(rec, changedColumns);
    }

    /**
     * Tells the listeners that a record was deleted.  Called by {@link Record#delete()} only when
     * there are listeners.
     */
    void notifyDeleted(Record rec) {
        for (ConnectionListener listener : new ArrayList<>(listeners))
            listener.recordDeleted(rec);
    }

    /**
     * Re-apply the schema last set with {@link #setSchema(String)} to the underlying JDBC connection.
     * <br><br>
     * In PostgreSQL, {@code SET search_path} (what JDBC {@code setSchema} executes) is transactional:
     * if it was issued inside a transaction that is later rolled back, the search path silently reverts.
     * The next transaction would then run against the wrong schema.  {@link #rollback()} calls this
     * method automatically.  Code that rolls back the same physical JDBC connection by other means
     * (for example an ORM sharing the connection) should call this method right after its rollback.
     * <br><br>
     * This does nothing if no schema was set through this object or if the database is not PostgreSQL
     * (other databases do not treat the schema/catalog switch as transactional).  Failure to re-apply is logged
     * as an error and rethrown, since continuing would run in the wrong schema.
     *
     * @throws SQLException if the schema cannot be re-applied
     */
    public void reassertSchema() throws SQLException {
        if (desiredSchema == null || ctype != ConnectionType.PostgreSQL || conn == null)
            return;
        try {
            conn.setSchema(desiredSchema);
        } catch (SQLException | RuntimeException e) {
            logger.error("Failed to re-assert schema '" + desiredSchema + "' after rollback", e);
            throw e;
        }
    }

    /**
     * Execute an SQL statement provided in a string.
     * <br><br>
     * The SQL string may contain parameters indicated by the '?' character.
     * A variable number of arguments to this method are used to fill those parameters.
     * Each argument gets applied to each '?' parameter in the same order as they appear
     * in the SQL statement. An SQL prepared statement is used.
     * <br><br>
     * This is a convenience method and mainly useful in isolated situations where there aren't other SQL operations
     * within the same connection occurring.  Remember, each REST service has its own connection.
     * <br><br>
     * This method normally takes a variable argument list representing the consecutive parameters.
     * However, this method also accepts a single argument (which must be an <code>ArrayList</code>) that
     * represents the parameters rather than an in-line list of parameters.
     * <br><br>
     * @param sql the SQL statement to execute
     * @param args the parameter values for the SQL statement
     * @throws SQLException if a database access error occurs
     *
     * @see Command#execute(String, Object...)
     */
    public void execute(String sql, Object... args) throws SQLException {
        try (Command cmd = newCommand()) {
            cmd.execute(sql, args);
        }
    }

    /**
     * Executes the given SQL statement immediately (outside any transaction).
     *
     * @param  sql the SQL statement to be executed
     * @throws SQLException if a database access error occurs
     */
    public void executeImmediate(String sql) throws SQLException {
        try (Statement stmt = conn.createStatement()) {
            conn.setAutoCommit(true);
            stmt.executeUpdate(sql);
            conn.setAutoCommit(false);
        }
    }

    /**
     * This is the main way of creating a new Command instance.
     *
     * @return a new Command instance for this connection
     */
    public Command newCommand() {
        try {
            return new Command(this);
        } catch (SQLException e) {
            e.printStackTrace();
        }
        return null;
    }

    /**
     * Create a new {@link QueryBuilder} that uses this connection's
     * {@link SchemaGraph} for automatic join resolution.  The connection
     * is stored in the builder so that the no-argument
     * {@code fetchAll()}, {@code fetchOne()}, and {@code fetchAllJSON()}
     * methods can be used without passing a connection explicitly.
     *
     * @return a new QueryBuilder instance
     * @throws SQLException if the schema graph cannot be obtained
     *
     * @see QueryBuilder
     */
    public QueryBuilder newQueryBuilder() throws SQLException {
        return new QueryBuilder(this);
    }

    /**
     * Read in the first record and then close it.
     * The record can be updated or deleted if it was a single-table select and
     * the primary key was selected.
     * <br><br>
     * The SQL string may contain parameters indicated by the '?' character.
     * A variable number of arguments to this method are used to fill those parameters.
     * Each argument gets applied to each '?' parameter in the same order as they appear
     * in the SQL statement. An SQL prepared statement is used.
     * <br><br>
     * This is a convenience method and mainly useful in isolated situations where there aren't other SQL operations
     * within the same connection occurring.  Remember, each REST service has its own connection.
     * <br><br>
     * This method normally takes a variable argument list representing the consecutive parameters.
     * However, this method also accepts a single argument (which must be an <code>Array</code>) that
     * represents the parameters rather than an in-line list of parameters.
     * <br><br>
     * @param sql the SQL query to execute
     * @param args the parameter values for the SQL statement
     * @return the Record or null if none
     * @throws Exception if a database access error occurs
     *
     * @see Command#fetchOne(String, Object...)
     */
    public Record fetchOne(String sql, Object... args) throws Exception {
        try (Command cmd = newCommand()) {
            return cmd.fetchOne(sql, args);
        }
    }

    /**
     * Same as <code>fetchOne</code> except returns a JSON object.
     *
     * @param sql the SQL query to execute
     * @param args the parameter values for the SQL statement
     * @return the JSON object or <code>null</code> if none
     * @throws Exception if a database access error occurs
     *
     * @see #fetchOne(String, Object...)
     */
    public JSONObject fetchOneJSON(String sql, Object... args) throws Exception {
        Record r = fetchOne(sql, args);
        return r != null ? r.toJSON() : null;
    }

    /**
     * Same as <code>fetchOne</code> except adds the columns to an existing JSON object passed in.
     *
     * @param obj the JSON object to add columns to
     * @param sql the SQL query to execute
     * @param args the parameter values for the SQL statement
     * @return the JSON object passed in
     * @throws Exception if a database access error occurs
     *
     * @see #fetchOne(String, Object...)
     */
    public JSONObject fetchOneJSON(JSONObject obj, String sql, Object... args) throws Exception {
        Record r = fetchOne(sql, args);
        return r != null ? r.addToJSON(obj) : obj;
    }

    /**
     * Fetch all the records and close it.
     * The records can be updated or deleted if there was a single-table select and
     * the primary key was selected.
     * <br><br>
     * The SQL string may contain parameters indicated by the '?' character.
     * A variable number of arguments to this method are used to fill those parameters.
     * Each argument gets applied to each '?' parameter in the same order as they appear
     * in the SQL statement. An SQL prepared statement is used.
     * <br><br>
     * This is a convenience method and mainly useful in isolated situations where there aren't other SQL operations
     * within the same connection occurring.  Remember, each REST service has its own connection.
     * <br><br>
     * This method normally takes a variable argument list representing the consecutive parameters.
     * However, this method also accepts a single argument (which must be an <code>Array</code>) that
     * represents the parameters rather than an in-line list of parameters.
     * <br><br>
     * If no records are found, an empty list is returned.
     * <br><br>
     * @param sql the SQL query to execute
     * @param args the parameter values for the SQL statement
     * @return a list of records matching the query
     * @throws Exception if a database access error occurs
     *
     * @see Command#fetchAll(String, Object...)
     * @see #fetchAll(int, String, Object...)
     * @see #fetchAll(int, int, String, Object...)
     */
    public List<Record> fetchAll(String sql, Object... args) throws Exception {
        try (Command cmd = newCommand()) {
            return cmd.fetchAll(sql, args);
        }
    }

    /**
     * Same as <code>fetchAll</code> except returns a JSON array.
     *
     * @param sql the SQL query to execute
     * @param args the parameter values for the SQL statement
     * @return a JSON array of records
     * @throws Exception if a database access error occurs
     *
     * @see #fetchAll(String, Object...)
     */
    public JSONArray fetchAllJSON(String sql, Object... args) throws Exception {
        return Record.toJSONArray(fetchAll(sql, args));
    }

    /**
     * Fetch all (but no more than max) of the records and close it.
     * The records can be updated or deleted if there was a single-table select and
     * the primary key was selected.
     * <br><br>
     * The SQL string may contain parameters indicated by the '?' character.
     * A variable number of arguments to this method are used to fill those parameters.
     * Each argument gets applied to each '?' parameter in the same order as they appear
     * in the SQL statement. An SQL prepared statement is used.
     * <br><br>
     * This is a convenience method and mainly useful in isolated situations where there aren't other SQL operations
     * within the same connection occurring.  Remember, each REST service has its own connection.
     * <br><br>
     * This method normally takes a variable argument list representing the consecutive parameters.
     * However, this method also accepts a single argument (which must be an <code>Array</code>) that
     * represents the parameters rather than an in-line list of parameters.
     * <br><br>
     * If no records are found, an empty list is returned.
     * <br><br>
     * @param max the maximum number of records to return
     * @param sql the SQL query to execute
     * @param args the parameter values for the SQL statement
     * @return a list of records matching the query
     * @throws Exception if a database access error occurs
     *
     * @see Command#fetchAll(String, Object...)
     * @see #fetchAll(int, int, String, Object...)
     * @see #fetchAll(String, Object...)
     */
    public List<Record> fetchAll(int max, String sql, Object... args) throws Exception {
        try (Command cmd = newCommand()) {
            return cmd.fetchAll(max, sql, args);
        }
    }

    /**
     * Same as <code>fetchAll</code> except returns a JSON array.
     *
     * @param max the maximum number of records to return
     * @param sql the SQL query to execute
     * @param args the parameter values for the SQL statement
     * @return a JSON array of records
     * @throws Exception if a database access error occurs
     *
     * @see #fetchAll(int, String, Object...)
     */
    public JSONArray fetchAllJSON(int max, String sql, Object... args) throws Exception {
        return Record.toJSONArray(fetchAll(max, sql, args));
    }

    /**
     * Group the result set into groups of records the size of <code>max</code> records in each group.
     * Retrieve the group indicated by <code>page</code> (starting at zero) and then close it.
     * The records can be updated or deleted if there was a single-table select and
     * the primary key was selected.
     * <br><br>
     * The SQL string may contain parameters indicated by the '?' character.
     * A variable number of arguments to this method are used to fill those parameters.
     * Each argument gets applied to each '?' parameter in the same order as they appear
     * in the SQL statement. An SQL prepared statement is used.
     * <br><br>
     * This is a convenience method and mainly useful in isolated situations where there aren't other SQL operations
     * within the same connection occurring.  Remember, each REST service has its own connection.
     * <br><br>
     * This method normally takes a variable argument list representing the consecutive parameters.
     * However, this method also accepts a single argument (which must be an <code>Array</code>) that
     * represents the parameters rather than an in-line list of parameters.
     * <br><br>
     * If no records are found, an empty list is returned.
     * <br><br>
     * @param page starts at zero
     * @param max the maximum number of records per page
     * @param sql the SQL query to execute
     * @param args the parameter values for the SQL statement
     * @return a list of records for the specified page
     * @throws Exception if a database access error occurs
     *
     * @see Command#fetchAll(int, int, String, Object...)
     * @see #fetchAll(int, String, Object...)
     * @see #fetchCount(String, Object...)
     */
    public List<Record> fetchAll(int page, int max, String sql, Object... args) throws Exception {
        try (Command cmd = newCommand()) {
            return cmd.fetchAll(page, max, sql, args);
        }
    }

    /**
     * Same as <code>fetchAll</code> except returns a JSON array.
     *
     * @param page starts at zero
     * @param max the maximum number of records per page
     * @param sql the SQL query to execute
     * @param args the parameter values for the SQL statement
     * @return a JSON array of records for the specified page
     * @throws Exception if a database access error occurs
     *
     * @see #fetchAll(int, int, String, Object...)
     */
    public JSONArray fetchAllJSON(int page, int max, String sql, Object... args) throws Exception {
        return Record.toJSONArray(fetchAll(page, max, sql, args));
    }

    /**
     * Returns <code>true</code> if there are any records matching the given SQL statement and <code>false</code> otherwise.
     * <br><br>
     * The check is implemented as a plain {@link #fetchOne fetchOne} of the
     * caller's query --- {@code fetchOne} already appends {@code LIMIT 1}
     * (per dialect), so the engine can short-circuit after the first
     * matching row.  This avoids relying on {@code SELECT EXISTS(...)},
     * which is portable in SQL but produces a column whose default name
     * (and value type --- {@link Boolean} versus {@link Integer}) varies
     * across JDBC drivers and so cannot be read back uniformly.
     *
     * @param sql the SQL query to test for existence
     * @param args the parameter values for the SQL statement
     * @return true if any records exist, false otherwise
     * @throws Exception if a database access error occurs
     */
    public boolean exists(String sql, Object... args) throws Exception {
        return fetchOne(sql, args) != null;
    }

    /**
     * This method returns the total number of records that would be returned with a given select
     * in an efficient manner.  It is very useful when using the paging facility.
     * <br><br>
     * On the other hand, this method executes a costly SQL query so should be used only when necessary.
     * This would mainly be in conjunction with paging.
     * <br><br>
     * Implementation note: the caller's query is wrapped as
     * {@code SELECT COUNT(*) AS n FROM (...) tmp123}.  The explicit
     * {@code AS n} alias keeps the result column name portable across
     * drivers (some return {@code count}, others {@code count(*)}), and
     * the table alias is written without the {@code AS} keyword because
     * Oracle rejects {@code AS} on derived-table aliases.
     *
     * @param sql the SQL query to count
     * @param args the parameter values for the SQL statement
     * @return the total number of records that would be returned
     * @throws Exception if a database access error occurs
     * @see #fetchAll(int, int, String, Object...)
     */
    public long fetchCount(String sql, Object ... args) throws Exception {
        try (Command cmd = newCommand()) {
            sql = "select count(*) as n from (" + sql + ") tmp123";
            Record rec = cmd.fetchOne(sql, args);
            return rec.getLong("n");
        }
    }

    /**
     * Execute a select statement returning a Kiss Cursor (not a database cursor) that may be used to
     * obtain each subsequent row.  This is useful when a large number of records
     * is possible and fetching all into memory at one time is unneeded.  This can
     * save a significant amount of memory since only one record is in memory at a time.
     * <br><br>
     * The SQL string may contain parameters indicated by the '?' character.
     * A variable number of arguments to this method are used to fill those parameters.
     * Each argument gets applied to each '?' parameter in the same order as they appear
     * in the SQL statement. An SQL prepared statement is used.
     * <br><br>
     * This method normally takes a variable argument list representing the consecutive parameters.
     * However, this method also accepts a single argument (which must be an <code>ArrayList</code>) that
     * represents the parameters rather than an in-line list of parameters.
     * <br><br>
     * @param sql the sql statement with ? parameters
     * @param args the parameter values
     * @return a Cursor for iterating through the results
     * @throws SQLException if a database access error occurs
     * @throws IOException if an I/O error occurs
     *
     * @see Cursor
     * @see #fetchAll(String, Object...)
     * @see #fetchOne(String, Object...)
     * @see #query(int, String, Object...)
     */
    public Cursor query(String sql, Object ... args) throws SQLException, IOException {
        try (Command cmd = newCommand()) {
            return cmd.query(false, 0, 0, sql, args);
        }
    }

    /**
     * Execute a select statement returning a Kiss Cursor (not a database cursor) that may be used to
     * obtain each subsequent row.
     * <br><br>
     * The maximum number of records returned is given by <code>max</code>.
     * This is useful when a large number of records
     * is possible and fetching all into memory at one time is unneeded.  This can
     * save a significant amount of memory since only one record is in memory at a time.
     * <br><br>
     * The SQL string may contain parameters indicated by the '?' character.
     * A variable number of arguments to this method are used to fill those parameters.
     * Each argument gets applied to each '?' parameter in the same order as they appear
     * in the SQL statement. An SQL prepared statement is used.
     * <br><br>
     * This method normally takes a variable argument list representing the consecutive parameters.
     * However, this method also accepts a single argument (which must be an <code>ArrayList</code>) that
     * represents the parameters rather than an in-line list of parameters.
     * <br><br>
     * @param max the maximum number of records to return
     * @param sql the sql statement with ? parameters
     * @param args the parameter values
     * @return a Cursor for iterating through the results
     * @throws SQLException if a database access error occurs
     * @throws IOException if an I/O error occurs
     *
     * @see Cursor
     * @see #fetchAll(String, Object...)
     * @see #fetchOne(String, Object...)
     * @see #query(String, Object...)
     */
    public Cursor query(int max, String sql, Object ... args) throws SQLException, IOException {
        try (Command cmd = newCommand()) {
            return cmd.query(false, 0, max, sql, args);
        }
    }

    /**
     * Execute a select statement returning a Kiss Cursor (not a database cursor) that may be used to
     * obtain each subsequent row.  This version is used for paging results.
     * The total result set is broken down into <code>max</code> sized pages (starting at zero)
     * You can then choose which group of <code>max</code> records wanted.
     * <br><br>
     * The <code>page</code> parameter selects the desired page of results (starting at zero).
     * <br><br>
     * The maximum number of records returned is given by <code>max</code>.
     * This is useful when a large number of records
     * is possible and fetching all into memory at one time is unneeded.  This can
     * save a significant amount of memory since only one record is in memory at a time.
     * <br><br>
     * The SQL string may contain parameters indicated by the '?' character.
     * A variable number of arguments to this method are used to fill those parameters.
     * Each argument gets applied to each '?' parameter in the same order as they appear
     * in the SQL statement. An SQL prepared statement is used.
     * <br><br>
     * This method normally takes a variable argument list representing the consecutive parameters.
     * However, this method also accepts a single argument (which must be an <code>ArrayList</code>) that
     * represents the parameters rather than an in-line list of parameters.
     * <br><br>
     * @param page starting at zero
     * @param max the maximum number of records per page
     * @param sql the sql statement with ? parameters
     * @param args the parameter values
     * @return a Cursor for iterating through the results
     * @throws SQLException if a database access error occurs
     * @throws IOException if an I/O error occurs
     *
     * @see Cursor
     * @see #fetchAll(String, Object...)
     * @see #fetchOne(String, Object...)
     * @see #query(String, Object...)
     */
    public Cursor query(int page, int max, String sql, Object ... args) throws SQLException, IOException {
        try (Command cmd = newCommand()) {
            return cmd.query(false, page, max, sql, args);
        }
    }

    /**
     * A single row of primary-key metadata as returned by
     * {@code DatabaseMetaData.getPrimaryKeys(catalog, schema, table)}: the owning schema
     * (may be null, depending on the database), the primary-key column name, and its
     * 1-based position within a composite key (KEY_SEQ).
     */
    static final class PrimaryKeyRow {
        final String schema;
        final String column;
        final int keySeq;

        PrimaryKeyRow(String schema, String column, int keySeq) {
            this.schema = schema;
            this.column = column;
            this.keySeq = keySeq;
        }
    }

    /**
     * Collapse primary-key metadata rows that describe more than one schema down to the
     * rows of a single schema, ordered by KEY_SEQ.
     * <br><br>
     * {@code DatabaseMetaData.getPrimaryKeys} called with no catalog/schema restriction
     * returns one row per schema in which a table of that name exists.  On a database
     * where the same table name is deployed in several schemas -- for example, one
     * schema per tenant plus a shared "master" schema, as PostgreSQL allows -- a simple
     * single-column primary key therefore comes back once per schema instead of once,
     * which is indistinguishable from a genuine composite key unless something accounts
     * for it.  This method is that accounting, and it is applied unconditionally as a
     * second guard regardless of whether the caller already tried to narrow the JDBC
     * call to the connection's current schema/catalog -- so it also protects the case
     * where that narrowing wasn't possible or didn't take effect for a given driver.
     * <br><br>
     * A genuinely composite key -- several different columns in one schema -- is
     * unaffected: those rows all share one schema, so none of them are filtered out, and
     * they are returned in KEY_SEQ order.
     *
     * @param rows the raw primary-key rows, in the order returned by the driver
     * @param currentSchema the connection's current schema/catalog if known, else null
     * @return the column names of the selected schema's primary key, in KEY_SEQ order
     */
    static List<String> resolvePrimaryKeyColumns(List<PrimaryKeyRow> rows, String currentSchema) {
        List<String> colnames = new ArrayList<>();
        if (rows.isEmpty())
            return colnames;
        LinkedHashSet<String> schemas = new LinkedHashSet<>();
        for (PrimaryKeyRow row : rows)
            schemas.add(row.schema);
        String chosenSchema;
        if (schemas.size() <= 1) {
            // Only one schema present (including the common case of a single, possibly
            // null, TABLE_SCHEM) -- nothing to filter.
            chosenSchema = schemas.iterator().next();
        } else {
            String match = null;
            if (currentSchema != null)
                for (String schema : schemas)
                    if (currentSchema.equalsIgnoreCase(schema)) {
                        match = schema;
                        break;
                    }
            // No match against the connection's current schema: fall back to whichever
            // schema's rows appeared first, so the result is deterministic rather than
            // dependent on driver-internal row ordering.
            chosenSchema = match != null ? match : rows.get(0).schema;
        }
        List<PrimaryKeyRow> filtered = new ArrayList<>();
        for (PrimaryKeyRow row : rows)
            if (Objects.equals(chosenSchema, row.schema))
                filtered.add(row);
        filtered.sort(Comparator.comparingInt(r -> r.keySeq));
        for (PrimaryKeyRow row : filtered)
            colnames.add(row.column);
        return colnames;
    }

    /**
     * Best-effort lookup of this connection's current schema, used to resolve which
     * schema's primary-key metadata to prefer when a table exists in several (see
     * {@link #resolvePrimaryKeyColumns}).  Returns null if the driver doesn't report one
     * -- {@code java.sql.Connection.getSchema()} is JDBC 4.1+, and some drivers (older
     * ones, and SQLite, which has no schema concept) throw
     * {@code SQLFeatureNotSupportedException} rather than return null.
     */
    private String currentSchema() {
        try {
            String schema = conn.getSchema();
            return (schema == null || schema.isEmpty()) ? null : schema;
        } catch (SQLException e) {
            return null;
        }
    }

    /**
     * Best-effort lookup of this connection's current catalog (the JDBC equivalent of
     * "current database" -- MySQL in particular has no separate schema concept and
     * reports the active database as the catalog).  Returns null if unavailable.
     */
    private String currentCatalog() {
        try {
            String catalog = conn.getCatalog();
            return (catalog == null || catalog.isEmpty()) ? null : catalog;
        } catch (SQLException e) {
            return null;
        }
    }

    /**
     * Query {@code DatabaseMetaData.getPrimaryKeys} for a table, narrowed to this
     * connection's current schema/catalog when the driver supports it, so that a table
     * deployed under the same name in several schemas (e.g. one schema per tenant) does
     * not return one copy of its primary key per schema.  PostgreSQL is narrowed by
     * schema (its {@code getSchema()} reports the first entry of {@code search_path});
     * MySQL, which has no independent schema concept, is narrowed by catalog; other
     * database types try both.  If the narrowed call comes back empty -- which can
     * happen if a particular driver's catalog/schema semantics don't line up the way
     * assumed here -- this falls back to the original unnarrowed (null, null) call so
     * existing behavior for that database type is preserved.  Rows from more than one
     * schema can therefore still come back; {@link #resolvePrimaryKeyColumns} is the
     * second, always-applied guard against that.
     * <br><br>
     * A table name that states its schema ({@code schema.table}, or {@code catalog.schema.table};
     * for MySQL {@code database.table}) is looked up in that schema only.
     */
    private List<PrimaryKeyRow> queryPrimaryKeyRows(String table) throws SQLException {
        final String[] scope = metadataScope();
        final String[] parts = table.split("\\.");
        if (parts.length > 1) {
            final String name = parts[parts.length - 1];
            final String qualifier = parts[parts.length - 2];
            if (ctype == ConnectionType.MySQL)
                return readPrimaryKeyRows(qualifier, null, name);
            return readPrimaryKeyRows(parts.length > 2 ? parts[parts.length - 3] : scope[0], qualifier, name);
        }
        final String catalog = scope[0];
        final String schema = scope[1];
        List<PrimaryKeyRow> rows = readPrimaryKeyRows(catalog, schema, table);
        if (rows.isEmpty() && (catalog != null || schema != null))
            rows = readPrimaryKeyRows(null, null, table);
        return rows;
    }

    /**
     * Determines the {catalog, schema} pair to pass to {@code DatabaseMetaData} so a read is
     * narrowed to this connection's current schema/catalog (PostgreSQL by schema, MySQL by
     * catalog, others both; an unsupported one comes back null and is a no-op).  Every metadata
     * read that takes a table name must use this: passing null/null makes PostgreSQL return the
     * table from every schema, which in a schema-per-tenant database mixes tenants' (and the
     * master schema's) definitions.
     */
    private String[] metadataScope() {
        String catalog = null;
        String schema = null;
        switch (ctype) {
            case PostgreSQL:
                schema = currentSchema();
                break;
            case MySQL:
                catalog = currentCatalog();
                break;
            default:
                schema = currentSchema();
                catalog = currentCatalog();
                break;
        }
        return new String[]{catalog, schema};
    }

    /**
     * A string identifying the current catalog/schema scope, for keying caches of metadata
     * so a schema switch on a shared connection (or a JVM-wide cache) never serves another
     * schema's answer.
     */
    String metadataScopeKey() {
        final String[] scope = metadataScope();
        return (scope[0] == null ? "" : scope[0]) + "/" + (scope[1] == null ? "" : scope[1]);
    }

    private List<PrimaryKeyRow> readPrimaryKeyRows(String catalog, String schema, String table) throws SQLException {
        List<PrimaryKeyRow> rows = new ArrayList<>();
        try (ResultSet r = dmd.getPrimaryKeys(catalog, schema, table)) {
            while (r.next())
                rows.add(new PrimaryKeyRow(r.getString("TABLE_SCHEM"), r.getString("COLUMN_NAME"), r.getInt("KEY_SEQ")));
        }
        return rows;
    }

    /**
     * Return the name of the column that is the table's primary key.  Throws an exception of
     * the table has a composite primary key.
     * <br><br>
     * Resolving the underlying metadata is shared with {@link #getPrimaryColumns(String)} --
     * see that method for how a table deployed under the same name in several schemas (as
     * happens on a multi-tenant database with one schema per tenant) is resolved down to a
     * single schema's primary key before this method decides composite-or-not.
     *
     * @param table the table name
     * @return the primary key column name
     * @throws SQLException if a database access error occurs or table has a composite primary key
     *
     * @see #getPrimaryColumns(String table)
     */
    public String getPrimaryColumnName(String table) throws SQLException {
        String colname = primaryColName.get(table);
        if (colname == null) {
            List<String> colnames = getPrimaryColumns(table);
            if (colnames.size() > 1)
                throw new SQLException("Primary column is composit");
            colname = colnames.get(0);
            primaryColName.put(table, colname);
        }
        return colname;
    }

    /**
     * Returns a list of column names that make up the primary key.
     * <br><br>
     * {@code DatabaseMetaData.getPrimaryKeys} returns one row per schema in which a table of
     * that name exists.  Called with no catalog/schema restriction, that means a table
     * deployed under the same name in several schemas -- as happens on a multi-tenant
     * database with one schema per tenant -- returns its primary key column once per schema,
     * which looks indistinguishable from a genuine composite key unless something accounts
     * for it.  This method narrows the lookup to this connection's current schema/catalog
     * where the driver supports it, and always applies {@link #resolvePrimaryKeyColumns} as a
     * second guard, so a single-column key comes back as exactly one column regardless of how
     * many schemas the table exists in, while a genuinely composite key (several different
     * columns in one schema) is still returned in full.
     * <br><br>
     * <b>Caching assumption:</b> the result is cached by table name alone, not by schema.
     * This is safe because a Kiss {@code Connection} is expected to be bound to one
     * schema/catalog for its entire life (e.g. a fixed connection string, or a per-request
     * PostgreSQL {@code search_path} set once before any service code runs) and not changed
     * mid-life by application code after primary-key metadata may already have been cached.
     * An application that does change a connection's current schema after use would need its
     * own cache invalidation; Kiss does not attempt to detect that case.
     *
     * @param table the table name, which may state its schema ({@code schema.table})
     * @return a list of primary key column names
     * @throws SQLException if a database access error occurs
     *
     * @see #getPrimaryColumnName(String)
     */
    public List<String> getPrimaryColumns(String table) throws SQLException {
        List<String> colnames = primaryColumns.get(table);
        if (colnames == null) {
            List<PrimaryKeyRow> rows = queryPrimaryKeyRows(table);
            if (rows.isEmpty())
                throw new SQLException("No primary column");
            colnames = resolvePrimaryKeyColumns(rows, currentSchema());
            primaryColumns.put(table, colnames);
        }
        return colnames;
    }

    /**
     * This is the primary method of creating a new row in a table.  First, the new row would be created with this method.
     * Then the columns would be filled with the methods in the Record class.  Finally, the addRecord() method would be called
     * to perform the operation.
     *
     * @param table the table name
     * @return a new Record instance for the specified table
     *
     * @see Record#set(String, Object)
     * @see Record#addRecord()
     * @see Record#addRecordAutoInc()
     */
    public Record newRecord(String table) {
        return new Record(this, table);
    }

    /**
     * Tests to see if a specified table exists.
     * Returns true if it does and false otherwise.
     *
     * @param table the table name to test
     * @return true if the table exists, false otherwise
     */
    public boolean tableExists(String table) {
        String schema = null;

        table = table.replaceAll("\\[", "");
        table = table.replaceAll("]", "");
        if (table.indexOf('.') >= 0) {
            String[] parts = table.split("\\.");
            schema = parts[parts.length - 2];
            table = parts[parts.length - 1];
        }

        if (TableExistenceCache.containsKey(table))
            return TableExistenceCache.get(table);
        boolean res = false;
        try (Command cmd = newCommand()) {
            if (schema == null)
                schema = "%";
            try (Cursor cursor = cmd.query("select count(*) from information_schema.tables where table_schema like ? and table_name = ?", schema, table)) {
                if (cursor.isNext()) {
                    Record rec = cursor.getRecord();
                    res = rec.getLong("count(*)") != 0;
                }
            } catch (Exception e) {
                return false;
            }
        }
        TableExistenceCache.put(table, res);
        return res;
    }

    /**
     * The width reported by {@link #getColumnWidth(String, String)} for a column that has no length limit
     * (text, or a character type declared without a length) or whose width could not be determined.  It is
     * {@link Integer#MAX_VALUE}, which is also what PostgreSQL and SQL Server report for such columns, so
     * {@code value.length() > connection.getColumnWidth(table, column)} is never true for them.
     */
    public static final int UNLIMITED_COLUMN_WIDTH = Integer.MAX_VALUE;

    /** The size reported by {@link #declaredColumnSize} when the table has no such column. */
    static final int NO_SUCH_COLUMN = -1;

    /**
     * (metadata scope | table.column), lower case, to the declared size of the column, for every column found.
     * JVM-wide and shared by all connections, because the same table has the same definition for every connection
     * to the same schema; the scope is part of the key because it can differ per schema (see
     * {@link #metadataScopeKey()}).  A table's definition does not change while an application runs, so entries are
     * never invalidated.  A column that was not found is not cached: it may be added later (a schema patch).
     */
    private static final Map<String, Integer> columnSizeCache = new ConcurrentHashMap<>();

    /**
     * Returns the declared width, in characters, of a column of the connection's current schema, read from the
     * database metadata at run time instead of being repeated as a constant in Java.  It is meant for checking a
     * value against the column before writing it, so the check always agrees with the schema.
     * <br><br>
     * <b>Caching.</b>  Each answer is read once and then remembered for the life of the JVM, per current
     * schema/catalog (the scope, so a connection that is switched to another schema, or a different tenant's
     * connection, never gets another schema's answer), table and column.  The cache is thread-safe and shared by all
     * connections.  Names are case-insensitive for the cache and for matching the column (the table name is passed to
     * the driver as given).  The match is exact: a {@code _} in a table or column name is a character, not the
     * single-character wildcard that {@link #getColumnSize} hands to {@code DatabaseMetaData.getColumns}.
     * <br><br>
     * <b>Result.</b>  The width in characters (the unit JDBC reports character columns in) for a bounded character
     * column.  {@link #UNLIMITED_COLUMN_WIDTH} for a text column or one declared without a length, for a column the
     * driver reports no positive size for, and for a column that does not exist; this never throws because a column
     * is missing.  (A caller that must tell a missing column from an unlimited one cannot use this method.  Note
     * that a missing column is not remembered, so that a column added later is picked up.)
     * <br><br>
     * <b>Metadata failure.</b>  An {@link SQLException} raised by the database while reading the metadata is not
     * hidden: it propagates, because treating an outage as "unlimited" would quietly switch a check off.  A caller
     * that prefers a never-throwing lookup catches it and uses {@link #UNLIMITED_COLUMN_WIDTH}.
     *
     * @param table  the table name
     * @param column the column name
     * @return the width in characters, or {@link #UNLIMITED_COLUMN_WIDTH}
     * @throws SQLException if the database could not provide the table's metadata
     */
    public int getColumnWidth(String table, String column) throws SQLException {
        final int size = declaredColumnSize(table, column);
        return size <= 0 ? UNLIMITED_COLUMN_WIDTH : size;
    }

    /**
     * The declared size of a column exactly as the driver reports it (it may be 0 or huge), from the cache shared
     * with {@link #getColumnWidth(String, String)}; {@link #NO_SUCH_COLUMN} if the column is not in the table.
     * Used by {@link ExternalFile}, which must tell a missing column from an unlimited one.
     */
    int declaredColumnSize(String table, String column) throws SQLException {
        if (table == null || column == null)
            return NO_SUCH_COLUMN;
        final String key = metadataScopeKey() + "|" + table.toLowerCase(Locale.ROOT) + "." + column.toLowerCase(Locale.ROOT);
        final Integer cached = columnSizeCache.get(key);
        if (cached != null)
            return cached;
        final HashMap<String, ColumnInfo> cols = getColumnInfo(table);
        if (cols == null)
            return NO_SUCH_COLUMN;
        ColumnInfo ci = cols.get(column);
        if (ci == null)
            for (final Map.Entry<String, ColumnInfo> e : cols.entrySet())
                if (e.getKey().equalsIgnoreCase(column)) {
                    ci = e.getValue();
                    break;
                }
        if (ci == null)
            return NO_SUCH_COLUMN;
        final int size = ci.getColumnSize();
        columnSizeCache.put(key, size);
        return size;
    }

    /**
     * Manly useful in CHAR or VARCHAR columns, this method returns the maximum size of the column.
     * <br><br>
     * This reads the metadata on every call, matches the column name as a {@code DatabaseMetaData} pattern (so a
     * {@code _} or {@code %} in the name matches other characters), and answers -1 for a column it cannot find.
     * To check a value against a column's width, use {@link #getColumnWidth(String, String)}, which is cached, exact,
     * and answers {@link #UNLIMITED_COLUMN_WIDTH} for a column with no limit.
     *
     * @param table the table name
     * @param cname the column name
     * @return the maximum size of the column
     * @throws SQLException if a database access error occurs
     */
    public int getColumnSize(String table, String cname) throws SQLException {
        final String[] scope = metadataScope();
        int size = readColumnSize(scope[0], scope[1], table, cname);
        if (size == -1 && (scope[0] != null || scope[1] != null))
            size = readColumnSize(null, null, table, cname);
        return size;
    }

    private int readColumnSize(String catalog, String schema, String table, String cname) throws SQLException {
        try (ResultSet columns = dmd.getColumns(catalog, schema, table, cname)) {
            if (columns.next())
                return Integer.parseInt(columns.getString("COLUMN_SIZE"));
            return -1;
        }
    }

    /**
     * Return the underlying java.sql.Connection associated with this Connection.
     *
     * @return the underlying JDBC Connection object
     */
    public java.sql.Connection getSQLConnection() {
        return conn;
    }

    /**
     * Modifies an SQL statement to limit the number of rows returned.
     * This is needed since different databases do it differently.
     *
     * A max less than 1 means all records (no max).
     *
     * This method assumes that the SQL statement is not ending in any closing character (like ";").
     *
     * @param max the limit of number of records to return
     * @param sql the SQL statement to be modified
     * @return the modified SQL statement
     */
    String limit(int max, String sql) {
        if (max < 1)  //  all
            return sql;
        switch (ctype) {
            case PostgreSQL:
            case MySQL:
            case SQLite:
                return sql + " limit " + max;
            case MicrosoftServer:
                return "select top " + max + sql.trim().substring(6);
            case Oracle:
                return sql + " offset 0 rows fetch next " + max + " rows only";
            default:
                return sql;
        }
    }

    /**
     * Read a single page worth of records.  Useful for screens that page.
     *
     * @param pageNumber starting at zero
     * @param maxRecords number of records in each page
     * @param sql the SQL statement to modify
     * @return the modified SQL statement with paging
     */
    String page(int pageNumber, int maxRecords, String sql) {
        if (pageNumber == 0)
            return limit(maxRecords, sql);
        if (maxRecords < 1)  //  all
            return sql;
        switch (ctype) {
            case PostgreSQL:
            case MySQL:
            case SQLite:
                return sql + " limit " + maxRecords + " offset " + (pageNumber * maxRecords);
            case MicrosoftServer:
            case Oracle:
                return sql + " offset " + (pageNumber * maxRecords) + " rows fetch next " + maxRecords + " rows only";
            default:
                return sql;
        }
    }

    /**
     * Returns the database type.
     *
     * @return the ConnectionType enum value for this connection
     */
    public ConnectionType getDBType() {
        return ctype;
    }

    /**
     * Utility method to convert a Java Date into an SQL Timestamp.
     *
     * @param dt the Java Date to convert
     * @return the SQL Timestamp or null if input is null
     */
    public static java.sql.Timestamp toTimestamp(Date dt) {
        return dt == null ? null : new java.sql.Timestamp(dt.getTime());
    }

    /**
     * Utility method to convert an integer date into an SQL Timestamp.
     *
     * @param dt YYYYMMDD
     * @return the SQL Timestamp or null if input is 0
     */
    public static java.sql.Timestamp toTimestamp(int dt) {
        return dt == 0 ? null : new java.sql.Timestamp(DateUtils.toDate(dt).getTime());
    }

    /**
     * Utility method to convert a Java Date into an SQL Date.
     *
     * @param dt the Java Date to convert
     * @return the SQL Date or null if input is null
     */
    public static java.sql.Date toDate(Date dt) {
        return dt == null ? null : new java.sql.Date(dt.getTime());
    }

    /**
     * Utility method to convert an integer date into an SQL Date.
     *
     * @param dt YYYYMMDD
     * @return the SQL Date or null if input is 0
     */
    public static java.sql.Date toDate(int dt) {
        return dt == 0 ? null : new java.sql.Date(DateUtils.toDate(dt).getTime());
    }

    /**
     * Sets the connection-wide delete callback method.  This callback
     * gets called whenever <code>Record.delete()</code> is called.
     *
     * @param  deleteCallback  the callback function to be set
     * @return                 the previous delete callback
     */
    public BiConsumer<String,Object> setDeleteCallback(BiConsumer<String,Object> deleteCallback) {
        BiConsumer<String,Object> oldCallback = this.deleteCallback;
        this.deleteCallback = deleteCallback;
        return oldCallback;
    }

    /**
     * Set the default schema for the connection.  This is the schema that
     * will be used if no schema is specified in a query.
     *
     * The schema is remembered and automatically re-applied after {@link #rollback()}, because in
     * PostgreSQL the search path is transactional and a rollback would otherwise revert it.
     *
     * @param  schema  the schema to set
     * @return         the previous schema
     * @throws SQLException if an error occurs setting the schema
     */
    public String setSchema(String schema) throws SQLException {
        String oldSchema = conn.getSchema();
        conn.setSchema(schema);
        desiredSchema = schema;
        schemaGraph = SchemaGraph.fromDatabase(this, schema);
        return oldSchema;
    }

    /**
     * Get the schema graph for the connection.
     *
     * @return the schema graph
     * @throws SQLException if the schema graph needs to be built and database metadata cannot be read
     */
    public SchemaGraph getSchemaGraph() throws SQLException {
        if (schemaGraph == null)
            schemaGraph = SchemaGraph.fromDatabase(this);
        return schemaGraph;
    }

    /**
     * Retrieves the current schema set for this connection.
     * If you set the schema and this method return null that means
     * the schema was not found.
     *
     * @return the name of the schema currently in use
     * @throws SQLException if a database access error occurs
     */
    public String getSchema() throws SQLException {
        return conn.getSchema();
    }

    /**
     * Normalize various date/time representations to JDBC-friendly types.
     * - Returns java.sql.Timestamp for instant-like values.
     * - Returns java.sql.Time for LocalTime.
     * - Leaves non-date values untouched.
     *
     * @param dt the object to convert
     * @return the converted object
     */
    static Object fixDate(Object dt) {
        if (dt == null)
            return null;

        // Already JDBC types — return as-is
        if (dt instanceof Timestamp)
            return dt;
        if (dt instanceof java.sql.Date)
            return new Timestamp(((java.sql.Date) dt).getTime());
        if (dt instanceof java.sql.Time)
            return dt; // time-of-day only; caller can decide how to use it

        // Legacy util types
        if (dt instanceof java.util.Date d)
            return new Timestamp(d.getTime());
        if (dt instanceof Calendar c)
            return new Timestamp(c.getTimeInMillis());

        // Modern java.time types (preferred)
        if (dt instanceof Instant i)
            return Timestamp.from(i);
        if (dt instanceof OffsetDateTime odt)
            return Timestamp.from(odt.toInstant());
        if (dt instanceof ZonedDateTime zdt)
            return Timestamp.from(zdt.toInstant());

        if (dt instanceof LocalDateTime ldt)
            // Interpret zone-less LDT via local zone → exact Instant → Timestamp
            return Timestamp.from(((LocalDateTime) dt).atZone(ZoneId.systemDefault()).toInstant());

        if (dt instanceof LocalDate ld)
            // Midnight at local zone
            return Timestamp.from(((LocalDate) dt).atStartOfDay(ZoneId.systemDefault()).toInstant());

        if (dt instanceof LocalTime lt)
            // Not a timestamp (no date). Preserve as SQL Time to avoid inventing a date.
            return java.sql.Time.valueOf((LocalTime) dt);

        // Unknown type — leave untouched
        return dt;
    }

    /**
     * Gets column information for the specified table, read from the connection's current
     * schema/catalog (see {@link #metadataScope}) and cached per scope+table.
     *
     * @param table the table name
     * @return a map of column names to ColumnInfo objects, or null if table is null or empty
     * @throws SQLException if a database access error occurs
     */
    HashMap<String, ColumnInfo> getColumnInfo(String table) throws SQLException {
        if (table == null || table.isEmpty())
            return null;
        final String[] scope = metadataScope();
        final String key = metadataScopeKey() + "|" + table;
        HashMap<String, ColumnInfo> colInfo = columnInfo.get(key);
        if (colInfo != null)
            return colInfo;
        colInfo = readColumnInfo(scope[0], scope[1], table);
        if (colInfo.isEmpty() && (scope[0] != null || scope[1] != null))
            colInfo = readColumnInfo(null, null, table);
        columnInfo.put(key, colInfo);
        return colInfo;
    }

    private HashMap<String, ColumnInfo> readColumnInfo(String catalog, String schema, String table) throws SQLException {
        final HashMap<String, ColumnInfo> colInfo = new HashMap<>();
        DatabaseMetaData meta = conn.getMetaData();
        try (ResultSet res = meta.getColumns(catalog, schema, table, null)) {
            while (res.next()) {
                //The table name is a pattern in which '_' matches any character; keep only the table asked for.
                final String tableName = res.getString("TABLE_NAME");
                if (tableName != null && !tableName.equalsIgnoreCase(table))
                    continue;
                String colName = res.getString("COLUMN_NAME");
                colInfo.put(colName, new ColumnInfo(colName,
                        res.getInt("DATA_TYPE"),
                        res.getInt("COLUMN_SIZE"),
                        res.getInt("NULLABLE")));
            }
        }
        return colInfo;
    }

}
