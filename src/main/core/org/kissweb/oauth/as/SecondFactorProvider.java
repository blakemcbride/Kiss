package org.kissweb.oauth.as;

/**
 * Optional second sign-in step for the authorization server: a one-time
 * code.  Register an implementation with
 * {@link AsExtensions#setSecondFactorProvider}; with none registered,
 * sign-in is user name and password only.
 * <br><br>
 * The framework generates the code (six digits), stores only a salted
 * hash of it, expires it ({@code OAuthSecondFactorCodeTtlSeconds}), allows
 * a limited number of entries ({@code OAuthSecondFactorMaxAttempts}), and
 * accepts it once.  The application only delivers it.  Consent is not
 * shown, and no authorization code is issued, until the code is entered.
 * <br><br>
 * The limits are per sign-in.  An application that needs limits per user
 * or per address across sign-ins applies them in
 * {@link UserAuthenticator#authenticate(String, String, jakarta.servlet.http.HttpServletRequest)},
 * in {@link #deliverCode}, and with {@link #codeRejected}.
 */
public interface SecondFactorProvider {

    /**
     * Send the code to the user, by email, text message, etc.
     * <br><br>
     * Called on a background thread after a correct password, so the
     * request is not available and the response does not wait.  A failure
     * is logged and not shown to the user.
     *
     * @param user          the user the {@link UserAuthenticator} returned
     * @param code          the code to send; do not log it
     * @param remoteAddress the connection address of the sign-in request
     */
    void deliverCode(AuthenticatedUser user, String code, String remoteAddress);

    /**
     * Whether a wrong password also leads to the code page (where no code
     * will work), so that the pages do not show whether it was right.
     * When false, a wrong password is reported on the login page.
     *
     * @return true (the default) to conceal the password result
     */
    default boolean concealPasswordResult() {
        return true;
    }

    /**
     * Told of each wrong code entered for a user whose password was correct.
     *
     * @param user          the user
     * @param remoteAddress the connection address of the request
     */
    default void codeRejected(AuthenticatedUser user, String remoteAddress) {
    }
}
