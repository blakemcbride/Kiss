package org.kissweb.llm;

/**
 * Thrown by {@link ToolChat#chat} when tools were offered and the provider reports that the model
 * cannot use them.  Not every provider reports this in a recognizable way.
 */
public class ToolsNotSupportedException extends Exception {

    ToolsNotSupportedException(String message) {
        super(message);
    }
}
