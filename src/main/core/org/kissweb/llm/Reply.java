package org.kissweb.llm;

import java.util.Collections;
import java.util.List;

/**
 * One reply from a model: text, requested tool calls, why it stopped, and token counts.
 *
 * @see ToolChat#chat(Conversation, List)
 */
public class Reply {

    /** Why the model stopped. */
    public enum StopReason {
        /** The model finished its answer. */
        FINISHED,
        /** The model wants the tools in {@link Reply#getToolCalls()} run. */
        WANTS_TOOLS,
        /** A length limit cut the reply short. */
        LENGTH,
        /** The model or the provider's filter declined to answer. */
        REFUSED
    }

    private final String text;
    private final List<ToolCall> toolCalls;
    private final StopReason stopReason;
    private final Integer inputTokens;
    private final Integer outputTokens;
    final String format;     // which wire format "state" is in
    final Object state;      // the provider's own form of this turn, sent back unchanged; may be null

    /**
     * Calls are reported only for a reply that completed: a truncated or refused reply may hold a
     * partial call, so its calls and its provider state are dropped.
     */
    Reply(String format, Object state, String text, List<ToolCall> calls, StopReason stopReason,
          Integer inputTokens, Integer outputTokens) {
        if (stopReason == StopReason.FINISHED && !calls.isEmpty())
            stopReason = StopReason.WANTS_TOOLS;
        else if (stopReason == StopReason.WANTS_TOOLS && calls.isEmpty())
            stopReason = StopReason.FINISHED;
        boolean complete = stopReason == StopReason.FINISHED || stopReason == StopReason.WANTS_TOOLS;
        this.format = format;
        this.state = complete ? state : null;
        this.text = text == null ? "" : text;
        this.toolCalls = complete ? Collections.unmodifiableList(calls) : Collections.emptyList();
        this.stopReason = stopReason;
        this.inputTokens = inputTokens;
        this.outputTokens = outputTokens;
    }

    /**
     * The text of the reply.
     *
     * @return the text, empty if there is none
     */
    public String getText() {
        return text;
    }

    /**
     * The tools the model wants run.
     *
     * @return the calls, in the model's order; empty unless the stop reason is {@code WANTS_TOOLS}
     */
    public List<ToolCall> getToolCalls() {
        return toolCalls;
    }

    /**
     * Why the model stopped.
     *
     * @return the stop reason
     */
    public StopReason getStopReason() {
        return stopReason;
    }

    /**
     * Whether tools must be run and the conversation sent again.
     *
     * @return {@code true} if the stop reason is {@code WANTS_TOOLS}
     */
    public boolean wantsTools() {
        return stopReason == StopReason.WANTS_TOOLS;
    }

    /**
     * Tokens in the request, as the provider counts them.
     *
     * @return the count, or {@code null} if the provider did not report it
     */
    public Integer getInputTokens() {
        return inputTokens;
    }

    /**
     * Tokens generated, as the provider counts them.
     *
     * @return the count, or {@code null} if the provider did not report it
     */
    public Integer getOutputTokens() {
        return outputTokens;
    }
}
