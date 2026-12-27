package org.kissweb.llm;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * A provider-neutral conversation: a system prompt followed by user turns, assistant turns and tool
 * results.  Each client translates it into its provider's wire format.
 *
 * <p>A turn recorded from a {@link Reply} also keeps the provider's own form of it (reasoning
 * blocks, signatures, call ids) and that is what is sent back to the same provider.  Another
 * provider is sent the neutral text and calls.</p>
 *
 * <p>A conversation is not safe for use by several threads at once.</p>
 *
 * @see ToolChat
 */
public class Conversation {

    enum Role { USER, ASSISTANT, TOOL_RESULT }

    static final class Turn {
        final Role role;
        final String text;              // the user text, assistant text or tool result
        final List<ToolCall> calls;     // assistant turns
        final String format;            // wire format of "state"
        final Object state;             // provider form of an assistant turn, or null
        final ToolCall call;            // the call a tool result answers
        final boolean error;            // the tool failed

        private Turn(Role role, String text, List<ToolCall> calls, String format, Object state,
                     ToolCall call, boolean error) {
            this.role = role;
            this.text = text == null ? "" : text;
            this.calls = calls;
            this.format = format;
            this.state = state;
            this.call = call;
            this.error = error;
        }
    }

    private String systemPrompt;
    private final List<Turn> turns = new ArrayList<>();

    /** Create a conversation with no system prompt. */
    public Conversation() {
    }

    /**
     * Create a conversation.
     *
     * @param systemPrompt the system prompt; may be {@code null}
     */
    public Conversation(String systemPrompt) {
        this.systemPrompt = systemPrompt;
    }

    /**
     * Set the system prompt.  Keep it, and the tool list, the same for the life of a conversation:
     * some providers reject or re-process history when either changes.
     *
     * @param systemPrompt the system prompt; may be {@code null}
     */
    public void setSystemPrompt(String systemPrompt) {
        this.systemPrompt = systemPrompt;
    }

    /**
     * The system prompt.
     *
     * @return the system prompt, or {@code null}
     */
    public String getSystemPrompt() {
        return systemPrompt;
    }

    /**
     * Add a user turn.
     *
     * @param text what the user said
     */
    public void addUser(String text) {
        turns.add(new Turn(Role.USER, text, null, null, null, null, false));
    }

    /**
     * Add an assistant turn from plain text, for example when restoring a saved history.
     *
     * @param text what the assistant said
     */
    public void addAssistant(String text) {
        turns.add(new Turn(Role.ASSISTANT, text, Collections.emptyList(), null, null, null, false));
    }

    /**
     * Add the model's reply.  A reply with neither text nor tool calls adds nothing.
     *
     * @param reply a reply returned by {@link ToolChat#chat}
     */
    public void add(Reply reply) {
        if (reply.getText().isEmpty() && reply.getToolCalls().isEmpty())
            return;
        turns.add(new Turn(Role.ASSISTANT, reply.getText(), reply.getToolCalls(), reply.format,
                reply.state, null, false));
    }

    /**
     * Add the result of a requested tool call.
     *
     * @param call   the call that was run
     * @param result what the tool returned
     */
    public void addToolResult(ToolCall call, String result) {
        turns.add(new Turn(Role.TOOL_RESULT, result, null, null, null, call, false));
    }

    /**
     * Report that a requested tool call failed, so the model can react to it.
     *
     * @param call    the call that failed
     * @param message what went wrong
     */
    public void addToolError(ToolCall call, String message) {
        turns.add(new Turn(Role.TOOL_RESULT, message == null || message.isEmpty() ? "The tool failed" : message,
                null, null, null, call, true));
    }

    /**
     * The number of turns, not counting the system prompt.
     *
     * @return the number of turns
     */
    public int size() {
        return turns.size();
    }

    /**
     * Drop all turns after the first {@code size}.  Use with a value previously returned by
     * {@link #size()} to abandon a question that failed or was cancelled.
     *
     * @param size the number of turns to keep
     */
    public void truncate(int size) {
        while (turns.size() > size)
            turns.remove(turns.size() - 1);
    }

    List<Turn> turns() {
        return turns;
    }
}
