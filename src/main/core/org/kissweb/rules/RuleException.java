package org.kissweb.rules;

/**
 * A problem with rules: the Morendo jar is missing, a rule file has an error, a rule's action
 * failed, or a {@link RuleSession} was used in a way it does not allow.  The message says which.
 *
 * @author Blake McBride
 */
public class RuleException extends RuntimeException {

    private static final long serialVersionUID = 1L;

    /**
     * Creates the exception.
     *
     * @param message what went wrong
     */
    public RuleException(String message) {
        super(message);
    }

    /**
     * Creates the exception.
     *
     * @param message what went wrong
     * @param cause the underlying error
     */
    public RuleException(String message, Throwable cause) {
        super(message, cause);
    }
}
