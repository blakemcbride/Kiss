package org.kissweb.llm;

import org.kissweb.json.JSONObject;

import java.util.UUID;

/**
 * A model's request that a tool be run.
 *
 * @see Reply#getToolCalls()
 */
public class ToolCall {

    private final String id;
    private final String name;
    private final JSONObject arguments;
    private final String argumentsError;

    ToolCall(String id, String name, JSONObject arguments) {
        this(id, name, arguments, null);
    }

    private ToolCall(String id, String name, JSONObject arguments, String argumentsError) {
        this.id = id == null || id.isEmpty() ? "call_" + UUID.randomUUID().toString().replace("-", "") : id;
        this.name = name;
        this.arguments = arguments == null ? new JSONObject() : arguments;
        this.argumentsError = argumentsError;
    }

    /** For providers that send the arguments as JSON text, which a model can get wrong. */
    static ToolCall fromText(String id, String name, String json) {
        if (json == null || json.trim().isEmpty())
            return new ToolCall(id, name, null);
        try {
            return new ToolCall(id, name, new JSONObject(json));
        } catch (RuntimeException e) {
            return new ToolCall(id, name, null, "The arguments are not a JSON object: " + json);
        }
    }

    /**
     * The identifier that ties a result to this call.
     *
     * @return the call id (generated when the provider supplies none)
     */
    public String getId() {
        return id;
    }

    /**
     * The name of the requested tool.  It is whatever the model asked for, so check it.
     *
     * @return the tool name
     */
    public String getName() {
        return name;
    }

    /**
     * The arguments the model supplied.  They are not validated against the tool's schema.
     *
     * @return the arguments; empty when there are none or they could not be read
     */
    public JSONObject getArguments() {
        return arguments;
    }

    /**
     * Why the arguments could not be read.  When this is not {@code null} the tool should not be
     * run; report the text back with {@link Conversation#addToolError(ToolCall, String)}.
     *
     * @return the problem, or {@code null} if the arguments were read
     */
    public String getArgumentsError() {
        return argumentsError;
    }
}
