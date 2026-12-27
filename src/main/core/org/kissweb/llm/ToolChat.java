package org.kissweb.llm;

import java.time.Duration;
import java.util.List;

/**
 * Multi-turn conversation with tool calling, implemented by {@link Anthropic}, {@link OpenAI},
 * {@link OpenRouter} and {@link Ollama}.
 *
 * <p>One call sends the whole {@link Conversation} with the list of {@link Tool}s the model may use
 * and returns one {@link Reply}.  Nothing is run and nothing is looped here: the caller records the
 * reply with {@link Conversation#add(Reply)}, runs any requested {@link ToolCall}s, records each
 * outcome, and calls again.</p>
 *
 * <pre>{@code
 * ToolChat ai = new Ollama("http://localhost:11434", "qwen3.5:9b");
 * List<Tool> tools = List.of(new Tool("get_temperature", "Current temperature of a city",
 *         new JSONObject("{\"type\":\"object\",\"properties\":{\"city\":{\"type\":\"string\"}},\"required\":[\"city\"]}")));
 * Conversation conversation = new Conversation("Use the tools to answer.");
 * conversation.addUser("How warm is it in Paris?");
 * Reply reply = null;
 * for (int round = 0; round < 10; round++) {
 *     reply = ai.chat(conversation, tools, Duration.ofSeconds(60));
 *     conversation.add(reply);
 *     if (!reply.wantsTools())
 *         break;
 *     for (ToolCall call : reply.getToolCalls())
 *         conversation.addToolResult(call, runTool(call.getName(), call.getArguments()));
 * }
 * System.out.println(reply.getText());
 * }</pre>
 *
 * <p>Every requested call must be given a result (or an error) before the next
 * {@code chat}.  To abandon a question part way, restore the history with
 * {@link Conversation#truncate(int)}.</p>
 *
 * <p><b>Cancelling:</b> interrupting the thread that is inside {@code chat} aborts the HTTP request
 * and throws {@link InterruptedException}.  A call that exceeds its timeout throws
 * {@link java.net.http.HttpTimeoutException}.  A model that cannot call tools throws
 * {@link ToolsNotSupportedException} where the provider says so.  Other failures throw an
 * {@code Exception} carrying the HTTP status and the provider's error body.</p>
 */
public interface ToolChat {

    /**
     * Send the conversation and return the model's next reply.  The conversation is not changed.
     *
     * @param conversation the system prompt and the turns so far
     * @param tools        the tools the model may request, or {@code null} or empty for none
     * @param timeout      the longest the whole call may take, or {@code null} for the client's default
     * @return the reply
     * @throws InterruptedException if the calling thread is interrupted
     * @throws java.net.http.HttpTimeoutException if the timeout passes
     * @throws ToolsNotSupportedException if tools were given and the provider reports the model cannot use them
     * @throws Exception if the request fails or the response cannot be parsed
     */
    Reply chat(Conversation conversation, List<Tool> tools, Duration timeout) throws Exception;

    /**
     * {@link #chat(Conversation, List, Duration)} with the client's default timeout.
     *
     * @param conversation the system prompt and the turns so far
     * @param tools        the tools the model may request, or {@code null} or empty for none
     * @return the reply
     * @throws Exception as for {@link #chat(Conversation, List, Duration)}
     */
    default Reply chat(Conversation conversation, List<Tool> tools) throws Exception {
        return chat(conversation, tools, null);
    }
}
