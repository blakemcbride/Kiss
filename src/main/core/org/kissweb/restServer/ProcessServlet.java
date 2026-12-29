package org.kissweb.restServer;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.kissweb.*;
import org.kissweb.json.JSONException;
import org.kissweb.json.JSONObject;
import org.kissweb.database.Connection;

import jakarta.servlet.AsyncContext;
import jakarta.servlet.ServletContext;
import jakarta.servlet.ServletOutputStream;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.Part;
import java.io.*;
import java.lang.reflect.InvocationTargetException;
import java.nio.charset.StandardCharsets;
import java.sql.SQLException;
import java.time.LocalDateTime;
import java.util.Enumeration;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Collectors;
import java.io.OutputStreamWriter;

/**
 * This class processes the incoming REST event queue.
 *
 * Author: Blake McBride
 * Date: 11/26/19
 */
public class ProcessServlet implements Runnable {

    private static final Logger logger = LogManager.getLogger(ProcessServlet.class);

    static final int MaxHold = 600;         // number of seconds to cache microservices before unloading them
    static final int CheckCacheDelay = 60;  // how often to check to unload microservices in seconds
    private ServletContext servletContext;

    private final HttpServletRequest request;
    private final HttpServletResponse response;
    private final AsyncContext asyncContext;
    private final ServletOutputStream out;
    private UserData ud;
    /** Database connection for the current request. */
    protected Connection DB;
    private byte [] binaryData;
    private boolean isBinaryReturn = false;
    /** True when streaming mode is active for this request. */
    private volatile boolean sseStreamingMode = false;
    /** The PrintWriter for streaming text content. */
    private PrintWriter streamWriter = null;
    private static final ThreadLocal<ProcessServlet> instance = new ThreadLocal<>();
    /** What a streaming service registered with RequestCleanup, kept until its stream ends. */
    private List<AutoCloseable> deferredCleanups;
    private JSONObject injson;
    private JSONObject outjson;

    /**
     * Creates a new ProcessServlet.
     *
     * @param packet the packet
     */
    ProcessServlet(org.kissweb.restServer.QueueManager.Packet packet) {
        request = (HttpServletRequest) packet.asyncContext.getRequest();
        response = (HttpServletResponse) packet.asyncContext.getResponse();
        asyncContext = packet.asyncContext;
        out = packet.out;
    }

    /**
     * Called by the executor when a new request is received.
     * This method is called in a separate thread.
     * It catches any exceptions that occur and logs them.
     * It then calls {@link #closeSession()} to release the database connection and
     * any other resources.
     */
    @Override
    public void run() {
        try {
            run2();
        } catch (Throwable e) {
            logger.error(e);
        } finally {
            // Defer cleanup if SSE streaming is ongoing – endSSEStream() will handle it.
            if (!sseStreamingMode) {
                closeSession();
            } else {
                // the stream may end on another thread: its cleanups go with the request
                deferredCleanups = RequestCleanup.detach();
            }
        }
    }

    enum ExecutionReturn {
        Success,
        NotFound,
        Error
    }

    /**
     * Get the absolute path of the root of the back-end application.
     *
     * @return the absolute path of the back-end application root
     */
    public String getRealPath() {
        return servletContext.getRealPath("/");
    }

    /**
     * Returns the ServletContext.
     *
     * @return the ServletContext instance
     */
    public ServletContext getServletContext() {
        return servletContext;
    }

    /**
     * Returns the HttpServletRequest.
     *
     * @return the HttpServletRequest instance
     */
    public HttpServletRequest getRequest() {
        return request;
    }

    /**
     * Return the number of files being uploaded.
     *
     * @return the number of files being uploaded
     * @see #getUploadFileName(int)
     * @see #getUploadBufferedInputStream(int)
     * @see #saveUploadFile(int)
     */
    public int getUploadFileCount() {
        int i = 0;
        for ( ; true ; i++) {
            Part filePart = null;
            try {
                filePart = request.getPart("_file-" + i);
            } catch (Exception ignored) {
            }
            if (filePart == null)
                break;
        }
        return i;
    }

    private String getFileName(final Part part) {
        final String partHeader = part.getHeader("content-disposition");
        for (String content : part.getHeader("content-disposition").split(";")) {
            if (content.trim().startsWith("filename")) {
                return content.substring(
                        content.indexOf('=') + 1).trim().replace("\"", "");
            }
        }
        return null;
    }

    /**
     * Returns the name of the file being uploaded.
     *
     * @param i beginning at 0
     * @return the name of the uploaded file, or null if not found
     * @see #getUploadFileCount()
     * @see #getUploadBufferedInputStream(int)
     * @see #saveUploadFile(int)
     */
    public String getUploadFileName(int i) {
        try {
            Part filePart = request.getPart("_file-" + i);
            return getFileName(filePart);
        } catch (Exception e) {
            return null;
        }
    }

    /**
     * Returns the file extension of a given file upload.
     *
     * @param i the file index starting from 0
     * @return the file extension, or null if not found
     */
    public String getUploadFileType(int i) {
        try {
            final Part filePart = request.getPart("_file-" + i);
            final String fn = getFileName(filePart);
            final int idx = fn.lastIndexOf('.');
            return idx == -1 ? "" : fn.substring(idx + 1);
        } catch (Exception e) {
            return null;
        }
    }

    /**
     * In file upload scenarios, this method returns a BufferedInputStream
     * associated with file number i.  When done, the stream must be
     * closed by the application.
     *
     * @param i starting from 0
     * @return a BufferedInputStream for the uploaded file, or null if not found
     * @see BufferedInputStream#close()
     * @see #getUploadFileCount()
     * @see #getUploadFileName(int)
     * @see #saveUploadFile(int)
     */
    public BufferedInputStream getUploadBufferedInputStream(int i) {
        try {
            Part filePart = request.getPart("_file-" + i);
            return new BufferedInputStream(filePart.getInputStream());
        } catch (Exception e) {
            return null;
        }
    }

    /**
     * In a file upload scenario, this method returns a byte array of the data that was uploaded.
     *
     * @param i starting from 0
     * @return the uploaded file data as a byte array
     * @throws IOException if an error occurs reading the file
     */
    public byte [] getUploadBytes(int i) throws IOException {
        BufferedInputStream bis = getUploadBufferedInputStream(i);
        if (bis == null)
            return null;
        byte [] ba = FileUtils.readAllBytes(bis);
        bis.close();
        return ba;
    }

    /**
     * Reads upload file "n", saves it to a temporary file, and returns the path to that file.
     *
     * @param n file number
     * @return the absolute path to the saved temporary file
     * @throws IOException if an error occurs during file operations
     *
     * @see #getUploadFileName(int)
     * @see #getUploadBufferedInputStream(int)
     */
    public String saveUploadFile(int n) throws IOException {
        File f = FileUtils.createReportFile("save", "tmp");
        try (
                BufferedInputStream bis = getUploadBufferedInputStream(n);
                BufferedOutputStream bos = new BufferedOutputStream(new FileOutputStream(f));
        ) {
            int c;
            while (-1 != (c = bis.read()))
                bos.write(c);
        }
        return f.getAbsolutePath();
    }

    /**
     * Reads upload file "n", saves it to the file name passed in, and returns the file name passed in
     *
     * @param n file number
     * @param fileName the name of the file to save the upload to
     * @return the fileName passed in
     * @throws IOException if an error occurs during file operations
     *
     * @see #getUploadFileName(int)
     * @see #getUploadBufferedInputStream(int)
     */
    public String saveUploadFile(int n, String fileName) throws IOException {
        try (
                BufferedInputStream bis = getUploadBufferedInputStream(n);
                BufferedOutputStream bos = new BufferedOutputStream(new FileOutputStream(fileName));
        ) {
            int c;
            while (-1 != (c = bis.read()))
                bos.write(c);
        }
        return fileName;
    }

    /**
     * When doing the file-upload method of REST service, everything gets transmitted as strings.
     * I need to convert them back to their correct type.
     * I am using 'S' as a standard to signify string.
     */
    private static Object getObject(HttpServletRequest request, String name) {
        final String value = request.getParameter(name);
        if (value != null) {
            if (!value.isEmpty()) {
                if (name.charAt(0) == '_') // no special processing - all strings
                    return value;
                if (value.charAt(0) == 'S')
                    return value.substring(1);
            }
            if (value.equals("true"))
                return true;
            if (value.equals("false"))
                return false;
            if (value.equals("null"))
                return null;
            if (value.contains("."))
                return Double.parseDouble(value);
            long lnum = Long.parseLong(value);
            if (lnum <= Integer.MAX_VALUE && lnum >= Integer.MIN_VALUE)
                return Integer.parseInt(value);
            else
                return lnum;
        } else
            return null;
    }

    /**
     * This is where the login gets validated and the web service gets processed.
     */
    private void run2() {
        instance.set(this);
        servletContext = request.getServletContext();
        String _className;
        String _method;
        outjson = new JSONObject();
        ProcessServlet.ExecutionReturn res;
        ThreadLevelCache.releaseThreadCaches();  // done in case a thread is re-used (as tomcat does)

        try {
            newDatabaseConnection();
        } catch (Throwable e) {
            errorReturn(response, "Unable to connect to the database", e);
            return;
        }

        _className = request.getParameter("_class");
        if (_className != null) {
            //  is file upload
            _method = request.getParameter("_method");
            logger.info("Enter back-end seeking UPLOAD service " + _className + "." + _method + "()");
            injson = new JSONObject();
            Enumeration<String> names = request.getParameterNames();
            while (names.hasMoreElements()) {
                String name = names.nextElement();
                Object value = getObject(request, name);
                injson.put(name, value);
            }
        } else {
            String charset = request.getCharacterEncoding();
            if (charset == null || charset.isEmpty())
                charset = "UTF-8";
            try (BufferedReader br = new BufferedReader(new InputStreamReader(request.getInputStream(), charset))) {
                String instr = br.lines().collect(Collectors.joining(System.lineSeparator()));
                injson = new JSONObject(instr);
            } catch (UncheckedIOException uioe) {
                // Handle client abort wrapped in UncheckedIOException
                if (isTomcatClientAbort(uioe)) {
                    logger.debug("Client closed connection - ignoring", uioe);
                    return;
                }
                errorReturn(response, "I/O error reading request body", uioe);
                return;
            } catch (IOException ioe) {
                // Handle direct IOException client aborts
                if (isTomcatClientAbort(ioe)) {
                    logger.debug("Client closed connection - ignoring", ioe);
                    return;
                }
                final String msg = ioe.getMessage();
                if (msg != null && (
                        msg.contains("Stream reset") ||
                                msg.contains("Broken pipe") ||
                                msg.contains("Connection reset"))) {
                    return; // ignore
                }
                errorReturn(response, "I/O error reading request body", ioe);
                return;
            } catch (JSONException je) {
                // Invalid JSON from bots, scanners, or misconfigured clients - log at debug level only
                logger.debug("Invalid JSON request received: " + je.getMessage());
                // Handle response directly to avoid ERROR level logging
                try {
                    if (DB != null) {
                        try {
                            DB.rollback();
                        } catch (SQLException ignored) {
                        }
                    }
                    response.setContentType("application/json");
                    response.setCharacterEncoding(StandardCharsets.UTF_8.name());
                    response.setStatus(200);
                    JSONObject errorJson = new JSONObject();
                    errorJson.put("_Success", false);
                    errorJson.put("_ErrorMessage", "Invalid JSON format");
                    errorJson.put("_ErrorCode", -1);
                    writeJsonText(errorJson.toString());
                    out.flush();
                    out.close();
                    asyncContext.complete();
                } catch (Exception ignored) {
                }
                return;
            } catch (Exception e) {                             // JSON etc.
                errorReturn(response, "Unable to parse request JSON", e);
                return;
            }
            _className = injson.getString("_class");
            _method = injson.getString("_method");
            logger.info("Enter back-end seeking REST service " + _className + "." + _method + "()");
        }

        if (_method == null  ||  _method.isEmpty()) {
            errorReturn(response, "missing _method", null);
            return;
        }

        if (_className.isEmpty()) {
            // Core method
            if (_method.equals("LoginRequired")) {
                logger.info("Login is " + (MainServlet.requiresAuthentication() ? "" : "not ") + "required");
                outjson.put("LoginRequired", MainServlet.requiresAuthentication());
                successReturn(response, outjson);
                return;
            } else if (_method.equals("Login")) {
                logger.info("Attempting user login for " + injson.getString("username"));
                try {
                    String uuid = login(injson.getString("username"), injson.getString("password"), outjson);
                    outjson.put("uuid", uuid);
                    successReturn(response, outjson);
                    logger.info("Login successful");
                    return;
                } catch (Exception e) {
                    logger.info("Login failure");
                    loginFailure(response, e);
                    return;
                }
            } else if (_method.equals("Logout")) {
                try {
                    String uuid = injson.getString("_uuid");
                    logger.info("Attempting logout for uuid " + uuid);
                    UserData ud = UserCache.findUser(uuid);
                    checkLogin(ud);  // Validate the user before logging them out
                    UserCache.removeUser(uuid);
                    outjson.put("success", true);
                    successReturn(response, outjson);
                    logger.info("Logout successful");
                    return;
                } catch (Exception e) {
                    logger.info("Logout failure - invalid session");
                    loginFailure(response, e);
                    return;
                }
            } else {
                logger.error("Incorrect internal method call.");
                errorReturn(response, "Incorrect internal method call.", null);
            }
        } else {
            // User defined method
            if (MainServlet.requiresAuthentication()) {
                if (MainServlet.shouldAllowWithoutAuthentication(_className, _method)) {
                    ud = UserCache.findUser(injson.getString("_uuid"));  // in case they are logged in
                    logger.info("Method " + _className + "." + _method + "() allowed without authentication");
                } else {
                    try {
                        logger.info("Validating uuid " + injson.getString("_uuid"));
                        ud = UserCache.findUser(injson.getString("_uuid"));
                        checkLogin(ud);
                    } catch (Exception e) {
                        logger.info("Login failure.");
                        loginFailure(response, e);
                        return;
                    }
                    logger.info("Login success");
                }
            } else {
                ud = UserCache.findUser(injson.getString("_uuid"));
                if (ud == null  &&  !MainServlet.shouldAllowWithoutAuthentication(_className, _method)) {
                    loginFailure(response, null);
                    return;     //  the response is complete; the service must not run
                }
            }
        }

        //  Let a registered application hook prepare the request's connection (e.g. select a
        //  per-tenant schema) now that authentication has completed.  A failure aborts the
        //  request before any service code runs.
        RequestConnectionPreparer preparer = MainServlet.getRequestConnectionPreparer();
        if (preparer != null  &&  DB != null) {
            try {
                preparer.prepare(DB, ud);
            } catch (Exception e) {
                errorReturn(response, "Unable to prepare the database connection for this request", e);
                return;
            }
        }

        //  Let a registered application hook decide whether this caller may invoke this method.
        //  Runs after the connection preparer, so the hook can query the database, and before
        //  the service is looked for, so a refused method never runs.
        RequestAuthorizer authorizer = MainServlet.getRequestAuthorizer();
        if (authorizer != null) {
            try {
                authorizer.authorize(DB, ud, _className, _method);
            } catch (Throwable e) {
                logger.info("Request refused by the application's authorizer: " + _className + "." + _method + "()");
                errorReturn(response, e.getMessage() != null ? e.getMessage() : "You are not permitted to do that.", e);
                return;
            }
        }

        res = (new GroovyService()).tryGroovy(this, response, _className, _method, injson, outjson);
        if (res == ProcessServlet.ExecutionReturn.Error)
            return;

        if (res == ProcessServlet.ExecutionReturn.NotFound) {
            res = (new org.kissweb.restServer.JavaService()).tryJava(this, response, _className, _method, injson, outjson);
            if (res == ProcessServlet.ExecutionReturn.Error)
                return;
        }

        if (res == ProcessServlet.ExecutionReturn.NotFound) {
            res = (new LispService()).tryLisp(this, response, _className, _method, injson, outjson);
            if (res == ProcessServlet.ExecutionReturn.Error)
                return;
        }
        if (res == ProcessServlet.ExecutionReturn.NotFound) {
            res = (new CompiledJavaService()).tryCompiledJava(this, response, _className, _method, injson, outjson);
            if (res == ProcessServlet.ExecutionReturn.Error)
                return;
        }

        if (res == ProcessServlet.ExecutionReturn.NotFound) {
            errorReturn(response, "No back-end code found for " + _className, null);
        } else {
            logger.info("REST service " + _className + "." + _method + "() executed successfully");
            successReturn(response, outjson);
        }
    }

    /**
     * Return binary data to the front-end.
     *
     * @param data the binary data to return
     */
    public void returnBinary(byte [] data) {
        isBinaryReturn = true;
        binaryData = data;
    }

    /**
     * Set the async timeout for the current request, in milliseconds.  A value of zero or less
     * means no timeout (the request may run to completion however long it takes).
     * <br><br>
     * Call this from a long-running service (for example one that waits on a slow LLM generation)
     * before the work begins.  Without it, the servlet container's default async timeout (typically
     * 30 seconds) applies, and a longer call is severed mid-flight -- which the front-end surfaces as
     * a generic "Error communicating with the server" message.  Normal requests need not call this;
     * they keep the default timeout as a safety net.
     *
     * @param ms the timeout in milliseconds; zero or less means no timeout
     */
    public void setTimeout(long ms) {
        asyncContext.setTimeout(ms);
    }

    /**
     * Initiates streaming mode for this request. Once streaming mode is enabled,
     * the service can send data incrementally to the front-end without buffering
     * the entire response.
     * <br><br>
     * This method must be called before any data is written using the streaming methods.
     * After calling this method, the normal JSON response mechanism is disabled.
     *
     * @param timeoutMs the timeout in milliseconds for the SSE stream
     * @throws IOException if an I/O error occurs while setting up the stream
     */
    public void initializeSSEStream(long timeoutMs) throws IOException {
        if (sseStreamingMode)
            throw new IllegalStateException("SSE Streaming mode is already initialized");

        if (timeoutMs <= 0)
            timeoutMs = 600_000L; // 10-minute default
        asyncContext.setTimeout(timeoutMs);
        
        sseStreamingMode = true;

        // Set the response headers
        response.setStatus(200);
        response.setContentType("text/event-stream");
        response.setHeader("Cache-Control", "no-cache");
        response.setHeader("Connection", "keep-alive");

        response.setCharacterEncoding(StandardCharsets.UTF_8.name());

        // Wrap the raw ServletOutputStream in a PrintWriter *with* auto-flush enabled – this
        // ensures each println / flush propagates immediately to the socket.
        if (streamWriter == null) {
            streamWriter = new PrintWriter(
                    new OutputStreamWriter(response.getOutputStream(), StandardCharsets.UTF_8),
                    true /* autoFlush */);
            streamWriter.println(": connected");
            streamWriter.println();   // blank line required by SSE spec
        }

        response.flushBuffer();
    }

    /**
     * Streams text content to the front-end. This method can be called multiple times
     * to send data incrementally.
     * <br><br>
     * Streaming mode must be initialized first using {@link #initializeSSEStream(long)}.
     * 
     * @param content the text content to stream
     * @throws IOException if an I/O error occurs while writing
     * @throws IllegalStateException if streaming mode is not initialized
     */
    public void streamSSEText(String content) throws IOException {
        if (!sseStreamingMode)
            throw new IllegalStateException("Streaming mode must be initialized first");
        if (streamWriter == null)
            throw new IllegalStateException("Text streaming not available for this content type");
        if (content == null)
            return;
        for (String line : content.split("\\n", -1))
            streamWriter.print("data: " + line + '\n');
        streamWriter.print('\n');
        streamWriter.flush();
    }

    /**
     * Streams error content to the front-end. This method can be called multiple times
     * to send data incrementally.
     * <br><br>
     * Streaming mode must be initialized first using {@link #initializeSSEStream(long)}.
     *
     * @param content the error content to stream
     * @throws IOException if an I/O error occurs while writing
     * @throws IllegalStateException if streaming mode is not initialized
     */
    public void streamSSEError(String content) throws IOException {
        if (!sseStreamingMode)
            throw new IllegalStateException("Streaming mode must be initialized first");
        if (streamWriter == null)
            throw new IllegalStateException("Text streaming not available for this content type");
        if (content == null)
            return;
        for (String line : content.split("\\n", -1))
            streamWriter.print("error: " + line + '\n');
        streamWriter.print('\n');
        streamWriter.flush();
    }

    /**
     * Streams a JSON object as a string to the front-end. This is useful for
     * sending structured data in streaming scenarios.
     * <br><br>
     * Streaming mode must be initialized first using {@link #initializeSSEStream(long)}.
     * 
     * @param jsonObject the JSON object to stream
     * @throws IOException if an I/O error occurs while writing  
     * @throws IllegalStateException if streaming mode is not initialized
     */
    public void streamSSEJSON(JSONObject jsonObject) throws IOException {
        streamSSEText(jsonObject.toString());
    }

    /**
     * Completes the streaming response and closes the connection.
     * This method should be called when all streaming data has been sent.
     * <br><br>
     * After calling this method, no more data can be streamed for this request.
     * 
     * @throws IOException if an I/O error occurs while closing
     */
    public void endSSEStream() throws IOException {
        // ensure this block runs only once
        if (!sseStreamingMode)
            return;

        // mark streaming finished early to avoid recursion / double-close
        sseStreamingMode = false;

        try {
            if (streamWriter != null) {
                streamWriter.print("data: [DONE]\n\n");
                streamWriter.flush();
                streamWriter.close();
            } else {
                out.flush();
            }
        } finally {
            try {
                asyncContext.complete();
            } catch (Exception e) {
                // ignore
            }
            // perform full cleanup (DB, thread-locals, etc.)
            closeSession();
        }
    }

    /**
     * Checks if streaming mode is currently active for this request.
     * 
     * @return true if streaming mode is active, false otherwise
     */
    public boolean isSseStreamingMode() {
        return sseStreamingMode;
    }

    /**
     * Close the database connection for the current web service request.
     * This does not do a commit or rollback.
     * <br><br>
     * Kiss normally automatically closes the database connection when a web service request ends.
     * This method allows the early closing of the database connection for times when the web service is long-running and the database connection is not needed.
     */
    public void closeConnection() {
        if (DB != null) {
            MainServlet.closeConnection(DB);
            DB = null;
        }
    }

    /**
     * Close the database connection for the current web service request.
     * Any uncommitted database operations will be rolled back if success is false.
     * <br><br>
     * Kiss normally automatically closes the database connection when a web service request ends.
     * This method allows the early closing of the database connection for times when the web service is long-running and the database connection is not needed.
     *
     * @param success if true, any uncommitted database operations will be committed; otherwise they will be rolled back
     */
    public void closeConnection(boolean success) {
        if (DB != null) {
            MainServlet.closeConnection(DB, success);
            DB = null;
        }
    }

    private void writeJsonText(String text) throws IOException {
        out.write(text.getBytes(StandardCharsets.UTF_8));
    }

    /**
     * Returns a successful response to the front-end.
     *
     * If the response has already been generated elsewhere, this does nothing.
     * If the database is open, it is committed.
     * The response is marked as successful and the error message is removed.
     * The response code is set to 200, which is the same as a successful response.
     * If a binary response was requested, the binary data is sent.  Otherwise, the JSON data is sent.
     * @param response the HTTP response to send the success back on
     * @param outjson the JSON data to send
     */
    private void successReturn(HttpServletResponse response, JSONObject outjson) {
        if (sseStreamingMode) {
            return;          // streaming mode active, response handled elsewhere
        }
        try {
            if (DB != null)
                DB.commit();
            outjson.put("_Success", true);
            outjson.put("_ErrorCode", 0);  // success
            outjson.put("_BootId", MainServlet.getBootId());
            response.setStatus(200);
            if (!isBinaryReturn) {
                response.setContentType("application/json");
                response.setCharacterEncoding(StandardCharsets.UTF_8.name());
                writeJsonText(outjson.toString());
            } else {
                response.setContentType("application/octet-stream");
                writeJsonText(outjson.toString() + "\003");
                if (binaryData != null) {
                    out.write(binaryData);
                    binaryData = null;
                    isBinaryReturn = false;
                }
            }
            out.flush();
            out.close();     // this causes the second response
        } catch (SQLException | IOException ignored) {
        } finally {
            try {
                asyncContext.complete();
            } catch (IllegalStateException ignore) {
                // The request may have already been completed by a streaming method.
            }
            // Note: closeSession() is now handled in the outer run() finally block
        }
    }

    private static final AtomicInteger errorNumber = new AtomicInteger(0);

    /**
     * Returns an error response to the front-end.
     * If the response has already been generated elsewhere, this does nothing.
     * If the database is open, it is rolled back.
     * The response is marked as unsuccessful and the error message is sent.
     * The response code is set to 200, which is the same as a successful response.
     * @param response the HTTP response to send the error back on
     * @param msg the error message to send
     * @param e the exception that caused the error, or null if none
     */
    void errorReturn(HttpServletResponse response, String msg, Throwable e) {
        //  A service that ran without authentication can signal it needs a logged-in user
        //  by throwing LoginRequiredException (via requireLogin()).  Route that to the
        //  standard "not logged in" response (_ErrorCode = 2) regardless of which service
        //  runner caught and forwarded it here.
        if (containsLoginRequired(e)) {
            loginFailure(response, e);
            return;
        }
        int errorCode;
        if (e instanceof ServerException)
            errorCode = ((ServerException) e).getErrorCode();
        else if (e instanceof UserException)
            errorCode = ((UserException) e).getErrorCode();
        else if (e instanceof LogException)
            errorCode = ((LogException) e).getErrorCode();
        else
            errorCode = -1;
        if (sseStreamingMode) {
            return;          // streaming mode active, response handled elsewhere
        }
        try {
            if (DB != null) {
                try {
                    DB.rollback();
                } catch (SQLException ignored) {
                }
            }
            response.setContentType("application/json");
            response.setCharacterEncoding(StandardCharsets.UTF_8.name());
            response.setStatus(200);
            JSONObject outjson = new JSONObject();
            outjson.put("_Success", false);
            outjson.put("_ErrorMessage", msg != null ? msg :(e != null ? e.getMessage() : "unspecified"));
            outjson.put("_ErrorCode", errorCode);
            if (!(e instanceof UserException))
                log_error(msg, e);
            writeJsonText(outjson.toString());
            out.flush();
            out.close();  //  this causes the second response
        } catch (Exception ignored) {
        } finally {
            try {
                asyncContext.complete();
            } catch (IllegalStateException ignore) {
                // The request may have already been completed by a streaming method.
            }
            // Note: closeSession() is now handled in the outer run() finally block
        }
    }

    private void loginFailure(HttpServletResponse response, Throwable e) {
        String msg = null;
        if (e != null) {
            msg = e.getMessage();
            if (msg == null) {
                Throwable t = e.getCause();
                if (t != null)
                    msg = t.getMessage();
            }
        }
        if (msg == null)
            msg = "Login failure.";
        if (DB != null) {
            try {
                DB.rollback();
            } catch (SQLException ignored) {
            }
        }
        // Note: closeSession() is now handled in the outer run() finally block
        response.setContentType("application/json");
        response.setCharacterEncoding(StandardCharsets.UTF_8.name());
        response.setStatus(200);
        JSONObject outjson = new JSONObject();
        outjson.put("_Success", false);
        outjson.put("_ErrorMessage", msg);
        outjson.put("_ErrorCode", 2);  // login failure
        outjson.put("_BootId", MainServlet.getBootId());
        try {
            writeJsonText(outjson.toString());
            out.flush();
            out.close();  //  this causes the second response
        } catch (IOException ignore) {
        }
        try {
            asyncContext.complete();
        } catch (IllegalStateException ignore) {
            // The request may have already been completed by a streaming method.
        }
    }

    /**
     * Determine if a string is empty.
     *
     * @param str the string to check
     * @return true if the string is empty, false otherwise
     */
    boolean isEmpty(final String str) {
        return str == null || str.isEmpty();
    }

    /**
     * Get all user data.
     *
     * @return the UserData instance for the current user, or null if not logged in
     */
    public UserData getUserData() {
        return ud;
    }

    /**
     * Get a specific user data element.
     *
     * @param key the key for the user data element
     * @return the user data element, or null if not found (or not logged in)
     */
    public Object getUserData(String key) {
        return ud == null ? null : ud.getUserData(key);
    }

    /**
     * Whether the current request is from a logged-in user.
     * <br><br>
     * Useful in a service registered with
     * {@link MainServlet#allowWithoutAuthentication(String, String)}, which runs whether
     * or not the caller is authenticated: branch on this to do one thing when logged in
     * and another when not.
     *
     * @return true if a valid user session is associated with this request
     *
     * @see #requireLogin()
     */
    public boolean isLoggedIn() {
        return ud != null;
    }

    /**
     * Require a logged-in user for the remainder of this service call.
     * <br><br>
     * Intended for a service registered with
     * {@link MainServlet#allowWithoutAuthentication(String, String)} that, after some
     * unauthenticated work, decides it needs an authenticated user.  When no user is
     * logged in this aborts the call with the standard "not logged in" response
     * (<code>_ErrorCode = 2</code>), the same response a normally-protected method
     * produces, so the front-end routes the user to login.
     *
     * @see #isLoggedIn()
     */
    public void requireLogin() {
        if (ud == null)
            throw new LoginRequiredException("Login required.");
    }

    /**
     * True if a LoginRequiredException appears anywhere in the cause chain.  Service
     * runners wrap the thrown exception (e.g. in InvocationTargetException) and forward
     * it to errorReturn, so the chain is walked rather than checking the top type.
     */
    private static boolean containsLoginRequired(Throwable e) {
        while (e != null) {
            if (e instanceof LoginRequiredException)
                return true;
            e = e.getCause();
        }
        return false;
    }

    /**
     * Returns the IP address of the client.
     *
     * @return the client's IP address
     */
    public String getRemoteAddr() {
        String remoteAddr = "";

        if (request != null) {
            try {
                remoteAddr = request.getHeader("X-FORWARDED-FOR");
                if (remoteAddr == null || "".equals(remoteAddr))
                    remoteAddr = request.getRemoteAddr();
            } catch (IllegalStateException ignored) {
                // Request object has been recycled (e.g. client disconnected during HTTP/2 stream)
            }
        }
        return remoteAddr;
    }

    /**
     * Get the current instance of the ProcessServlet.
     * This allows us a global way of getting the ProcessServlet instance associated with a particular thread / request.
     *
     * @return  the current instance
     */
    public static ProcessServlet getInstance() {
        return instance.get();
    }

    /**
     * Get the current connection to the database associated with this request.
     * This may be null if the database is not available.
     *
     * @return the current connection
     */
    public static Connection getConnection() {
        return instance.get().DB;
    }

    /**
     * Returns the input JSON object associated with this request.
     *
     * @return the JSON object
     */
    public static JSONObject getInjson() {
        return instance.get().injson;
    }

    /**
     * Returns the output JSON object associated with this request.
     * This is the object where the web service should place any data it wants to send back to the front-end.
     *
     * @return the JSON object
     */
    public static JSONObject getOutjson() {
        return instance.get().outjson;
    }

    private void log_error(final String str, final Throwable e) {
        if (e instanceof UserException)
            return;  //  no log
        if (e instanceof LogException)
            logger.warn(str + " " + e.getMessage());
        else
            logger.error(str, e);
    }

    private String login(String user, String password, JSONObject outjson) throws Exception {
        UserData ud = null;
        if (MainServlet.requiresAuthentication()) {
            try {
                ud = (UserData) GroovyClass.invoke(true, "Login", "login", null, DB, user, password, outjson, this);
            } catch (InvocationTargetException e) {
                logger.error("Login error", e.getTargetException());
            } catch (Exception e) {
                logger.error(e);
            }
            if (ud == null)
                throw new LogException("Invalid login.");
        } else
            ud = UserCache.newUser(user, password, null);
        return ud.getUuid();
    }

    private void checkLogin(UserData ud) throws Exception {
        if (ud == null)
            throw new UserException("You have been logged out due to inactivity. Please log in again.");
        LocalDateTime now = LocalDateTime.now();
        LocalDateTime timeout = ud.getLastAccessDate().plusSeconds(120);  // cache user data for 120 seconds
        if (MainServlet.requiresAuthentication() && now.isAfter(timeout)) {
            Boolean good = (Boolean) GroovyClass.invoke(true, "Login", "checkLogin", null, DB, ud, this);
            if (!good) {
                UserCache.removeUser(ud.getUuid());
                throw new LogException("Invalid login.");
            }
        }
        ud.setLastAccessDate(LocalDateTime.now());
    }

    private void newDatabaseConnection() throws SQLException {
        if (!MainServlet.hasDatabase())
            return;
        logger.info("Pool status - busy: " + MainServlet.getCpds().getNumBusyConnections() + 
                   ", idle: " + MainServlet.getCpds().getNumIdleConnections());
        final java.sql.Connection conn = MainServlet.getCpds().getConnection();
        conn.setAutoCommit(false);  //  all SQL operations require a commit but Kiss does a commit at the end of each service
        DB = new Connection(conn);
        String databaseSchema = (String) MainServlet.getEnvironment("DatabaseSchema");
        if (databaseSchema != null  &&  !databaseSchema.isEmpty())
            DB.setSchema(databaseSchema);
        logger.info("New database connection obtained - pool now busy: " + 
                   MainServlet.getCpds().getNumBusyConnections());
    }

    private void closeSession() {
        instance.remove();

        // Close what the service registered for the length of the request, before the
        // database connection goes.  Nothing is registered in the normal case.
        RequestCleanup.run();
        if (deferredCleanups != null) {
            RequestCleanup.run(deferredCleanups);
            deferredCleanups = null;
        }
        
        // Clean up streaming resources
        if (sseStreamingMode && streamWriter != null) {
            try {
                streamWriter.close();
            } catch (Exception e) {
                logger.warn("Error closing stream writer", e);
            }
            streamWriter = null;
        }
        sseStreamingMode = false;
        
        // Clean up database connection
        java.sql.Connection sconn = null;
        try {
            if (DB != null) {
                sconn = DB.getSQLConnection();
                DB.close();
            }
        } catch (SQLException e) {
            logger.error(e);
        } finally {
            DB = null;
        }
        try {
            if (sconn != null)
                sconn.close();
        } catch (SQLException e) {
            logger.error(e);
        }
    }

    /**
     * I want to ignore client disconnects that were caused by the client having a bad Internet connection.
     *
     * @param t
     * @return
     */
    private static boolean isTomcatClientAbort(Throwable t) {
        while (t != null) {
            if ("org.apache.catalina.connector.ClientAbortException".equals(t.getClass().getName()))
                return true;
            t = t.getCause();
        }
        return false;
    }

}
