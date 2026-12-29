package org.kissweb.restServer;

import org.kissweb.database.Connection;

/**
 * Application-registered hook that decides whether an authenticated caller may invoke a
 * particular web service method.
 * <br><br>
 * Register an implementation with {@link MainServlet#setRequestAuthorizer(RequestAuthorizer)}
 * (typically from <code>KissInit.groovy</code>).  When registered, {@link #authorize} is called
 * for every REST request, after authentication and after any
 * {@link RequestConnectionPreparer}, and before the service method runs.  If it throws, the
 * request is aborted with an error response and the service method never executes
 * (fail-closed).  When no authorizer is registered, every authenticated request proceeds — so
 * adding this interface changes no existing application's behavior.
 * <br><br>
 * <b>Why a central hook rather than a check inside each service.</b> Authentication answers
 * "who is this", which the framework already does once, centrally.  Authorization answers "may
 * they do this", and an application that answers it separately inside every service method is
 * relying on each method's author to remember — where forgetting produces no error, no warning,
 * and no failing test.  It simply leaves that method reachable by anyone with a session.  A hook
 * on the path every request already takes turns that default around: a method is reachable only
 * if the application's policy says so, and a newly added service is covered the moment it exists.
 * <br><br>
 * The hook is given the service class and method names rather than a resolved method object,
 * because it runs before dispatch decides which language runtime owns the service, and because
 * a policy expressed in terms of names can be written as data — a table, a configuration file, a
 * set of allowed pairs — instead of code.
 * <br><br>
 * Methods registered with {@link MainServlet#allowWithoutAuthentication(String, String)} still
 * reach this hook, with a <code>userData</code> of <code>null</code> when no valid session
 * accompanies the request.  An authorizer that only restricts authenticated callers should
 * return without doing anything in that case, leaving such methods to decide for themselves as
 * they already do.
 * <br><br>
 * The names are as the client sent them.  A policy should list what is allowed and refuse
 * everything else, so that a name written in an unexpected way is refused.
 *
 * @see RequestConnectionPreparer
 */
public interface RequestAuthorizer {

    /**
     * Decide whether this caller may invoke this service method.
     *
     * @param db the request's database connection, or null when the request carries none
     * @param userData the authenticated user, or null when the method is allowed without
     *                 authentication and no valid session accompanies the request
     * @param className the service class named by the request (for example
     *                  <code>"services/Users"</code>)
     * @param method the method named by the request
     * @throws Exception to refuse the request without running the service method; the message
     *                   is returned to the caller, so it should be written for whoever will
     *                   read it
     */
    void authorize(Connection db, UserData userData, String className, String method) throws Exception;
}
