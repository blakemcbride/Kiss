package org.kissweb.llm;

import org.kissweb.json.JSONArray;
import org.kissweb.json.JSONObject;
import org.kissweb.RestClient;

import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.net.URI;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Base64;
import java.util.List;
import java.util.function.Consumer;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import java.nio.file.Files;
import java.nio.file.Paths;

/**
 * Client for interacting with Anthropic's Claude API.
 *
 * <p>This class provides a simple interface for sending chat completion requests to Anthropic's
 * Messages API, supporting both text and image inputs as well as streaming responses.
 * It handles authentication, request construction, and response parsing.</p>
 *
 * <h2>Features</h2>
 * <ul>
 *   <li>Text and multimodal (text + image) chat completions</li>
 *   <li>Streaming and non-streaming response modes</li>
 *   <li>Multi-turn conversation with tool calling ({@link ToolChat})</li>
 *   <li>Configurable generation parameters (temperature, top-p sampling, max tokens)</li>
 *   <li>Model listing ({@link #getAvailableModels()})</li>
 *   <li>Built-in retry logic and timeout handling</li>
 * </ul>
 *
 * <h2>Basic Usage Example</h2>
 * <pre>{@code
 * // Initialize the client
 * Anthropic ai = new Anthropic("your-api-key", "claude-sonnet-4-20250514");
 *
 * // Simple text query
 * String response = ai.send("What is the capital of France?");
 * System.out.println(response);
 *
 * // Query with image
 * String answer = ai.send("What's in this image?", "/path/to/image.jpg");
 *
 * // Streaming response
 * ai.stream("Tell me a story",
 *     token -> System.out.print(token),  // Handle each token
 *     () -> System.out.println("\nDone!") // Called when complete
 * );
 * }</pre>
 *
 * <h2>Advanced Configuration</h2>
 * <pre>{@code
 * Anthropic ai = new Anthropic(apiKey, "claude-haiku-4-20250514");
 * ai.setTemperature(0.9f);  // More creative responses
 * ai.setMaxTokens(8192);    // Longer responses
 * }</pre>
 *
 * <p><b>Sampling parameters (temperature / top-p):</b> the Anthropic Messages API
 * rejects a request that specifies both {@code temperature} and {@code top_p} for
 * current models. By default this class sends neither, leaving sampling entirely up
 * to the model's own defaults. Calling {@link #setTemperature(float)} or
 * {@link #setSampling(float)} sends that one parameter; the two are mutually
 * exclusive, so calling one clears any prior setting of the other. See those methods
 * for details.</p>
 *
 * @author Kiss Web Development Framework
 * @see RestClient
 */
public class Anthropic implements ToolChat {

    private static String ANTHROPIC_URL = "https://api.anthropic.com/v1/messages";
    private static String ANTHROPIC_VERSION = "2023-06-01";
    private static String ANTHROPIC_MODELS_URL = "https://api.anthropic.com/v1/models?limit=1000";

    private final String apiKey; // Your Anthropic API key
    private final String url;    // Per-instance Messages URL, or null to use the static default
    private final String model;  // e.g. "claude-sonnet-4-20250514"

    // Sampling parameters are only included in the request body when the caller has
    // explicitly set them (see setTemperature/setSampling); by default neither is
    // sent and the model applies its own defaults. The two are mutually exclusive
    // because the Anthropic Messages API rejects requests specifying both.
    private float temperature = 0.7f;    // Generation randomness, used only if temperatureSet
    private boolean temperatureSet = false;
    private float topP = 0.7f;           // Nucleus sampling, used only if topPSet
    private boolean topPSet = false;
    private int maxTokens = 4096;     // Required by Anthropic API
    private boolean webSearch = false;   // When true, the server-side web search tool is offered

    private JSONObject lastResponse;  // Full JSON of last non-stream call
    private int lastHttpStatus;       // HTTP status of the last call
    private String lastErrorBody;     // Raw error body of the last failed call, else null
    private final RestClient restClient; // Re-used HTTP helper

    /**
     * Overrides the Anthropic Messages API endpoint URL used by this class.
     *
     * <p>This is a global setting: changing the URL affects all current and future
     * {@link Anthropic} instances created in this JVM, except those constructed with their own
     * URL via {@link #Anthropic(String, String, String)}.</p>
     *
     * <p>This is a JVM-global setting. A multi-tenant application that needs a different
     * endpoint per client instance should use the constructor overload that takes a URL
     * instead; that value is held by the instance and does not touch this default.</p>
     *
     * <p>This is primarily intended for testing, proxies, gateways, or Anthropic-compatible
     * endpoints.</p>
     *
     * @param url the full URL to use for Messages API requests (for example,
     *            {@code https://api.anthropic.com/v1/messages})
     */
    public static void setUrl(String url) {
        ANTHROPIC_URL = url;
    }

    /**
     * Overrides the Anthropic API version header value sent with requests.
     *
     * <p>This is a global setting: changing the version affects all current and future
     * {@link Anthropic} instances created in this JVM.</p>
     *
     * <p>The version is sent as the {@code anthropic-version} request header. Use this if you need
     * to pin to a specific API contract or test against a different version.</p>
     *
     * @param version the API version string to send (for example, {@code 2023-06-01})
     */
    public static void setVersion(String version) {
        ANTHROPIC_VERSION = version;
    }

    /**
     * Overrides the Anthropic Models endpoint URL used by {@link #getAvailableModels()}.
     *
     * <p>This is a global setting: changing the URL affects all current and future
     * {@link Anthropic} instances created in this JVM.</p>
     *
     * <p>This is primarily intended for testing, proxies, gateways, or Anthropic-compatible
     * endpoints.</p>
     *
     * @param url the full URL to use for model-listing requests (for example,
     *            {@code https://api.anthropic.com/v1/models?limit=1000})
     */
    public static void setModelsUrl(String url) {
        ANTHROPIC_MODELS_URL = url;
    }

    /**
     * Creates a new Anthropic client instance.
     *
     * @param apiKey Your Anthropic API key for authentication
     * @param model  The model identifier (e.g., "claude-sonnet-4-20250514", "claude-haiku-4-20250514")
     * @throws NullPointerException if apiKey or model is null
     */
    public Anthropic(String apiKey, String model) {
        this(apiKey, model, null);
    }

    /**
     * Creates a new Anthropic client instance that sends its requests to its own endpoint URL.
     *
     * <p>This is the per-instance alternative to the JVM-global {@link #setUrl(String)} and
     * is intended for multi-tenant use, where each client instance must have its own endpoint
     * without affecting any other instance. The URL is held by this instance only.</p>
     *
     * @param apiKey Your Anthropic API key for authentication
     * @param model  The model identifier (e.g., "claude-sonnet-4-20250514")
     * @param url    The full Messages API URL for this instance, or {@code null} or blank to use
     *               the class-wide default governed by {@link #setUrl(String)}
     * @throws NullPointerException if apiKey or model is null
     */
    public Anthropic(String apiKey, String model, String url) {
        this.url = (url == null || url.trim().isEmpty()) ? null : url.trim();
        this.apiKey = apiKey;
        this.model = model;

// Configure a reusable RestClient
        this.restClient = new RestClient();
        this.restClient.setTimeouts(Duration.ofSeconds(60), Duration.ofMinutes(5));
        this.restClient.setRetryPolicy(3, 500);
    }

    /* ----------------------------------------------------------------------
     * Configuration setters
     * ---------------------------------------------------------------------- */

    /**
     * Sets the temperature parameter for response generation.
     *
     * <p>Temperature controls the randomness of the model's output. Lower values make
     * the output more focused and deterministic, while higher values make it more
     * diverse and creative.</p>
     *
     * <p><b>Mutually exclusive with {@link #setSampling(float)}:</b> the Anthropic
     * Messages API rejects a request that specifies both {@code temperature} and
     * {@code top_p} for current models. Calling this method therefore clears any
     * top-p value previously set with {@link #setSampling(float)}, so only
     * {@code temperature} is sent on the next request. If neither setter is ever
     * called, no sampling parameter is sent at all and the model uses its own
     * default.</p>
     *
     * @param temperature Value between 0.0 and 1.0
     *                    <ul>
     *                      <li>0.0-0.3: Very focused, deterministic responses</li>
     *                      <li>0.4-0.7: Balanced creativity and coherence</li>
     *                      <li>0.8-1.0: More creative and varied responses</li>
     *                    </ul>
     */
    public void setTemperature(float temperature) {
        this.temperature = temperature;
        this.temperatureSet = true;
        this.topPSet = false;
    }

    /**
     * Sets the top-p (nucleus) sampling parameter.
     *
     * <p>Top-p sampling considers the smallest set of tokens whose cumulative
     * probability exceeds the specified value. This provides an alternative
     * to temperature for controlling randomness.</p>
     *
     * <p><b>Mutually exclusive with {@link #setTemperature(float)}:</b> the Anthropic
     * Messages API rejects a request that specifies both {@code temperature} and
     * {@code top_p} for current models. Calling this method therefore clears any
     * temperature value previously set with {@link #setTemperature(float)}, so only
     * {@code top_p} is sent on the next request. If neither setter is ever called, no
     * sampling parameter is sent at all and the model uses its own default.</p>
     *
     * @param topP Value between 0.0 and 1.0
     *             <ul>
     *               <li>0.1: Only very likely tokens</li>
     *               <li>0.5: Moderately likely tokens</li>
     *               <li>0.9: Wide range of tokens</li>
     *               <li>1.0: Consider all tokens</li>
     *             </ul>
     */
    public void setSampling(float topP) {
        this.topP = topP;
        this.topPSet = true;
        this.temperatureSet = false;
    }

    /**
     * Sets the maximum number of tokens to generate in the response.
     *
     * <p>Anthropic's API requires an explicit max_tokens value. Setting this higher
     * allows for longer responses but may increase latency and cost.</p>
     *
     * @param maxTokens The maximum tokens to generate (default: 4096)
     */
    public void setMaxTokens(int maxTokens) {
        this.maxTokens = maxTokens;
    }

    /**
     * Enables or disables the provider's server-side web search tool (off by default).
     *
     * <p>When enabled, the request carries
     * {@code "tools": [{"type": "web_search_20250305", "name": "web_search"}]} and the model may
     * consult the public web while generating. The provider runs the searches itself; the
     * returned text is the concatenation of all of the model's text, across the blocks that
     * surround the search calls. When disabled the request is unchanged. If the account or model
     * does not support web search the provider's HTTP error is thrown as usual (there is no
     * retry without the tool). Searches are billed by the provider in addition to tokens.</p>
     *
     * @param webSearch {@code true} to allow web search
     */
    public void setWebSearch(boolean webSearch) {
        this.webSearch = webSearch;
    }

    /* ----------------------------------------------------------------------
     * Public helpers – send and stream
     * ---------------------------------------------------------------------- */

    /**
     * Sends a synchronous chat completion request with optional image input.
     *
     * <p>This method blocks until the complete response is received. For long responses
     * or real-time feedback, consider using {@link #stream} instead.</p>
     *
     * <b>Example with image:</b>
     * <pre>{@code
     * String response = ai.send("Describe this chart", "/path/to/chart.png");
     * }</pre>
     *
     * @param query     The text prompt or question to send to the model
     * @param imagePath Path to an image file (JPEG, PNG, GIF, or WebP) to include in the request,
     *                  or {@code null} for text-only requests
     * @return The complete response text from the model
     * @throws Exception if the API request fails, the image cannot be read, or the response
     *                   cannot be parsed
     * @throws java.io.IOException if the image file cannot be read
     * @see #send(String) for text-only requests
     * @see #stream for streaming responses
     */
    public String send(String query, String imagePath) throws Exception {
        StringBuilder answer = new StringBuilder();
        stream(query, imagePath, answer::append, () -> {});
        lastResponse = null; // Streaming mode does not return full JSON in one chunk
        return answer.toString();
    }

    /**
     * Sends a synchronous text-only chat completion request.
     *
     * <p>Convenience method for text-only queries without image input.</p>
     *
     * <b>Example:</b>
     * <pre>{@code
     * String response = ai.send("Explain quantum computing in simple terms");
     * System.out.println(response);
     * }</pre>
     *
     * @param query The text prompt or question to send to the model
     * @return The complete response text from the model
     * @throws Exception if the API request fails or the response cannot be parsed
     * @see #send(String, String) for multimodal requests
     * @see #stream(String, Consumer, Runnable) for streaming responses
     */
    public String send(String query) throws Exception {
        return send(query, null);
    }

    /**
     * Sends a streaming chat completion request with optional image input.
     *
     * <p>This method returns immediately and invokes callbacks as response tokens arrive.
     * Ideal for long responses where you want to show progress to users in real-time.</p>
     *
     * <b>Example with streaming:</b>
     * <pre>{@code
     * StringBuilder response = new StringBuilder();
     * ai.stream("Write a short story", "/path/to/inspiration.jpg",
     *     token -> {
     *         System.out.print(token);        // Display as it arrives
     *         response.append(token);         // Collect full response
     *     },
     *     () -> System.out.println("\n\nStory complete!")
     * );
     * }</pre>
     *
     * @param query     The text prompt or question to send to the model
     * @param imagePath Path to an image file to include, or {@code null} for text-only
     * @param onToken   Callback invoked for each response token as it arrives.
     *                  Tokens may be partial words or punctuation.
     * @param onDone    Callback invoked when the response stream is complete
     * @throws Exception if the API request fails, the image cannot be read, or streaming fails
     * @throws NullPointerException if query, onToken, or onDone is null
     * @see #stream(String, Consumer, Runnable) for text-only streaming
     */
    public void stream(String query,
                       String imagePath,
                       Consumer<String> onToken,
                       Runnable onDone) throws Exception {

        JSONObject body = buildMessagesBody(query, imagePath);

        HttpRequest req = HttpRequest.newBuilder(URI.create(url != null ? url : ANTHROPIC_URL))
                .header("x-api-key", apiKey)
                .header("anthropic-version", ANTHROPIC_VERSION)
                .header("Content-Type", "application/json")
                .timeout(Duration.ofMinutes(10))
                .POST(HttpRequest.BodyPublishers.ofString(body.toString()))
                .build();

        lastHttpStatus = 0;
        lastErrorBody = null;

        HttpResponse<Stream<String>> resp =
                restClient.streamCall(req, HttpResponse.BodyHandlers.ofLines());

        lastHttpStatus = resp.statusCode();
        if (lastHttpStatus / 100 != 2) {
            // Errors arrive as a plain JSON body, not an SSE stream
            lastErrorBody = resp.body().collect(Collectors.joining("\n"));
            throw new Exception("Anthropic request failed with HTTP " + lastHttpStatus + ": " + lastErrorBody);
        }

        final boolean[] doneFired = {false};

        resp.body()
                .filter(line -> line.startsWith("data: "))
                .map(line -> line.substring(6).trim())
                .forEach(payload -> {
                    if (payload.startsWith("{")) {
                        JSONObject event = new JSONObject(payload);
                        String type = event.has("type") ? event.getString("type") : "";
                        if ("error".equals(type)) {
                            // A failure can also be reported mid-stream as an SSE error event
                            lastErrorBody = event.has("error") ? event.getJSONObject("error").toString() : payload;
                            throw new RuntimeException("Anthropic returned an error: " + lastErrorBody);
                        }
                        if ("content_block_delta".equals(type)) {
                            JSONObject delta = event.has("delta") ? event.getJSONObject("delta") : null;
                            if (delta != null && "text_delta".equals(delta.has("type") ? delta.getString("type") : "")) {
                                String text = delta.has("text") ? delta.getString("text") : "";
                                if (!text.isEmpty()) onToken.accept(text);
                            }
                        } else if ("message_stop".equals(type)) {
                            if (!doneFired[0]) {
                                doneFired[0] = true;
                                onDone.run();
                            }
                        }
                    }
                });

// Ensure onDone is always called even if message_stop event was not received
        if (!doneFired[0]) {
            onDone.run();
        }
    }

    /**
     * Sends a streaming text-only chat completion request.
     *
     * <p>Convenience method for streaming text-only queries without image input.</p>
     *
     * <b>Example:</b>
     * <pre>{@code
     * ai.stream("Explain the history of computing",
     *     token -> System.out.print(token),
     *     () -> System.out.println("\nExplanation complete.")
     * );
     * }</pre>
     *
     * @param query   The text prompt or question to send to the model
     * @param onToken Callback invoked for each response token as it arrives
     * @param onDone  Callback invoked when the response is complete
     * @throws Exception if the API request fails or streaming fails
     * @throws NullPointerException if any parameter is null
     * @see #stream(String, String, Consumer, Runnable) for multimodal streaming
     */
    public void stream(String query,
                       Consumer<String> onToken,
                       Runnable onDone) throws Exception {
        stream(query, null, onToken, onDone);
    }

    /* ----------------------------------------------------------------------
     * Conversation with tool calling
     * ---------------------------------------------------------------------- */

    private static final String FORMAT = "anthropic";

    /**
     * {@inheritDoc}
     *
     * <p>Uses the Messages API without streaming; the default timeout is 10 minutes.  The
     * configured max tokens, temperature or top-p, endpoint URL and web search apply as for
     * {@link #send(String)}.  The assistant's content blocks, thinking blocks and signatures
     * included, are kept and sent back unchanged.  A turn the provider pauses during its own web
     * search is continued within the same call.</p>
     */
    @Override
    public Reply chat(Conversation conversation, List<Tool> tools, Duration timeout) throws Exception {
        long deadline = ChatHttp.deadline(timeout, Duration.ofMinutes(10));
        lastHttpStatus = 0;
        lastErrorBody = null;
        lastResponse = null;

        JSONObject body = new JSONObject()
                .put("model", model)
                .put("max_tokens", maxTokens);
        if (temperatureSet)
            body.put("temperature", temperature);
        else if (topPSet)
            body.put("top_p", topP);
        String system = conversation.getSystemPrompt();
        if (system != null && !system.isEmpty())
            body.put("system", system);
        JSONArray toolArray = new JSONArray();
        if (tools != null)
            for (Tool tool : tools)
                toolArray.put(new JSONObject()
                        .put("name", tool.getName())
                        .put("description", tool.getDescription())
                        .put("input_schema", tool.getInputSchema()));
        if (webSearch)
            toolArray.put(new JSONObject()
                    .put("type", "web_search_20250305")
                    .put("name", "web_search"));
        if (toolArray.length() > 0)
            body.put("tools", toolArray);
        JSONArray messages = chatMessages(conversation);
        body.put("messages", messages);

        JSONArray content = new JSONArray();   // all the blocks of this turn
        int inputTokens = 0, outputTokens = 0;
        boolean counted = false;
        String stop;
        for (int pauses = 0; ; pauses++) {
            HttpResponse<String> resp = ChatHttp.post(
                    HttpRequest.newBuilder(URI.create(url != null ? url : ANTHROPIC_URL))
                            .header("x-api-key", apiKey)
                            .header("anthropic-version", ANTHROPIC_VERSION),
                    body, deadline);
            lastHttpStatus = resp.statusCode();
            if (lastHttpStatus / 100 != 2) {
                lastErrorBody = resp.body();
                throw ChatHttp.failure("Anthropic", lastHttpStatus, lastErrorBody, tools);
            }
            JSONObject json = new JSONObject(resp.body());
            lastResponse = json;
            JSONArray part = json.getJSONArray("content", true);
            for (int i = 0; i < part.length(); i++)
                content.put(part.getJSONObject(i));
            JSONObject usage = json.getJSONObject("usage");
            if (usage != null) {
                counted = true;
                inputTokens += usage.getInt("input_tokens", 0)
                        + usage.getInt("cache_creation_input_tokens", 0)
                        + usage.getInt("cache_read_input_tokens", 0);
                outputTokens += usage.getInt("output_tokens", 0);
            }
            stop = json.getString("stop_reason", "end_turn");
            if (!"pause_turn".equals(stop) || pauses >= 9)
                break;
            messages.put(new JSONObject().put("role", "assistant").put("content", part));
        }

        StringBuilder text = new StringBuilder();
        List<ToolCall> calls = new ArrayList<>();
        for (int i = 0; i < content.length(); i++) {
            JSONObject block = content.getJSONObject(i);
            String type = block.getString("type", "");
            if ("text".equals(type))
                text.append(block.getString("text", ""));
            else if ("tool_use".equals(type))
                calls.add(new ToolCall(block.getString("id"), block.getString("name"), block.getJSONObject("input")));
        }
        Reply.StopReason reason = switch (stop) {
            case "tool_use" -> Reply.StopReason.WANTS_TOOLS;
            case "max_tokens", "model_context_window_exceeded", "pause_turn" -> Reply.StopReason.LENGTH;
            case "refusal" -> Reply.StopReason.REFUSED;
            default -> Reply.StopReason.FINISHED;
        };
        return new Reply(FORMAT, content, text.toString(), calls, reason,
                counted ? inputTokens : null, counted ? outputTokens : null);
    }

    /** Translate the turns; consecutive user text and tool results share one user message. */
    private static JSONArray chatMessages(Conversation conversation) {
        JSONArray messages = new JSONArray();
        JSONArray userContent = null;
        for (Conversation.Turn turn : conversation.turns()) {
            if (turn.role == Conversation.Role.ASSISTANT) {
                userContent = null;
                JSONArray content;
                if (turn.state != null && FORMAT.equals(turn.format))
                    content = (JSONArray) turn.state;
                else {
                    content = new JSONArray();
                    if (!turn.text.isEmpty())
                        content.put(new JSONObject().put("type", "text").put("text", turn.text));
                    for (ToolCall call : turn.calls)
                        content.put(new JSONObject()
                                .put("type", "tool_use")
                                .put("id", call.getId())
                                .put("name", call.getName())
                                .put("input", call.getArguments()));
                }
                if (content.length() > 0)
                    messages.put(new JSONObject().put("role", "assistant").put("content", content));
                continue;
            }
            if (userContent == null) {
                userContent = new JSONArray();
                messages.put(new JSONObject().put("role", "user").put("content", userContent));
            }
            if (turn.role == Conversation.Role.USER)
                userContent.put(new JSONObject().put("type", "text").put("text", turn.text));
            else {
                JSONObject result = new JSONObject()
                        .put("type", "tool_result")
                        .put("tool_use_id", turn.call.getId())
                        .put("content", turn.text);
                if (turn.error)
                    result.put("is_error", true);
                userContent.put(result);
            }
        }
        return messages;
    }

    /* ----------------------------------------------------------------------
     * Model listing
     * ---------------------------------------------------------------------- */

    /**
     * Returns a list of models currently available from the Anthropic API.
     *
     * <p>Calls the Models API ({@code GET /v1/models}) and returns every model id
     * exactly as reported, in the order the provider lists them (no filtering or
     * sorting is applied). Requests up to 1000 models in one page, which covers the
     * current catalog; no further pagination is attempted.</p>
     *
     * <p>This call does not depend on the model configured in the constructor, so it
     * works even when this instance was constructed with a {@code null} or placeholder
     * model name.</p>
     *
     * @return the list of model ids reported by Anthropic
     * @throws Exception if the API request fails or the response cannot be parsed
     */
    public List<String> getAvailableModels() throws Exception {
        lastHttpStatus = 0;
        lastErrorBody = null;

        JSONObject headers = new JSONObject()
                .put("x-api-key", apiKey)
                .put("anthropic-version", ANTHROPIC_VERSION);

        JSONObject json = restClient.jsonCall("GET", ANTHROPIC_MODELS_URL, (String) null, headers);
        lastHttpStatus = restClient.getResponseCode();
        if (lastHttpStatus / 100 != 2) {
            lastErrorBody = restClient.getResponseString();
            throw new Exception("Anthropic request failed with HTTP " + lastHttpStatus + ": " + lastErrorBody);
        }
        lastResponse = json;

        List<String> models = new ArrayList<>();
        JSONArray data = json.getJSONArray("data");
        for (int i = 0; i < data.length(); i++)
            models.add(data.getJSONObject(i).getString("id"));
        return models;
    }

    /* ----------------------------------------------------------------------
     * Diagnostics helpers
     * ---------------------------------------------------------------------- */

    /**
     * Returns the complete JSON response from the last non-streaming API call.
     *
     * <p>Useful for debugging or accessing additional metadata such as token usage.
     * Returns {@code null} for streaming calls or if no non-streaming call has been
     * made yet.</p>
     *
     * <b>Response Structure Example:</b>
     * <pre>{@code
     * {
     *   "id": "msg_...",
     *   "type": "message",
     *   "role": "assistant",
     *   "model": "claude-sonnet-4-20250514",
     *   "usage": {
     *     "input_tokens": 25,
     *     "output_tokens": 50
     *   },
     *   "content": [{"type": "text", "text": "..."}]
     * }
     * }</pre>
     *
     * @return The full JSON response object, or {@code null} if not available
     * @see #getResponseCode() for HTTP status code
     * @see #getResponseString() for raw response text
     */
    public JSONObject getLastFullResponse() {
        return lastResponse;
    }

    /**
     * Returns the HTTP response code from the last API call.
     *
     * <p>Common response codes:</p>
     * <ul>
     *   <li>200 - Success</li>
     *   <li>400 - Bad request (invalid parameters)</li>
     *   <li>401 - Invalid API key</li>
     *   <li>429 - Rate limit exceeded</li>
     *   <li>500 - Server error</li>
     *   <li>529 - Overloaded</li>
     * </ul>
     *
     * @return The HTTP status code from the most recent API call, or 0 if no call has been made
     */
    public int getResponseCode() {
        return lastHttpStatus != 0 ? lastHttpStatus : restClient.getResponseCode();
    }

    /**
     * Returns the raw response string from the last API call.
     *
     * <p>Provides access to the complete HTTP response body as received from the server.
     * When a call fails (non-2xx HTTP status, or an error event received mid-stream),
     * the raw error text is retained here; the same text is also included in the
     * thrown exception's message.</p>
     *
     * @return The raw response text, or {@code null} if no response is available
     * @see #getLastFullResponse() for parsed JSON response
     */
    public String getResponseString() {
        return lastErrorBody != null ? lastErrorBody : restClient.getResponseString();
    }

    /* ----------------------------------------------------------------------
     * Private helper to build the payload
     * ---------------------------------------------------------------------- */

    /**
     * Builds the JSON request body for the Anthropic Messages API call.
     *
     * <p>Constructs a properly formatted request including model selection,
     * generation parameters, and message content with optional image data.
     * Always sets {@code "stream": true} since the send methods delegate to stream.</p>
     *
     * <p>{@code temperature} and {@code top_p} are included only when the caller has
     * explicitly set them via {@link #setTemperature(float)} / {@link #setSampling(float)}.
     * The two are mutually exclusive (each setter clears the other), so at most one of
     * them is ever sent — the current Anthropic Messages API rejects a request that
     * specifies both. When neither has been set, no sampling parameter is sent and the
     * model applies its own default.</p>
     *
     * @param query     The user's text prompt
     * @param imagePath Optional path to an image file to include
     * @return A JSONObject containing the complete request body
     * @throws Exception if image file cannot be read or encoded
     */
    private JSONObject buildMessagesBody(String query, String imagePath) throws Exception {
        JSONObject body = new JSONObject()
                .put("model", model)
                .put("max_tokens", maxTokens)
                .put("stream", true);

        if (temperatureSet)
            body.put("temperature", temperature);
        else if (topPSet)
            body.put("top_p", topP);

// Assemble user message content array
        JSONArray contentArray = new JSONArray()
                .put(new JSONObject()
                        .put("type", "text")
                        .put("text", query));

        if (imagePath != null) {
            byte[] imageBytes = Files.readAllBytes(Paths.get(imagePath));
            String base64Data = Base64.getEncoder().encodeToString(imageBytes);
            String mediaType = detectMediaType(imagePath);

            contentArray.put(new JSONObject()
                    .put("type", "image")
                    .put("source", new JSONObject()
                            .put("type", "base64")
                            .put("media_type", mediaType)
                            .put("data", base64Data)));
        }

        JSONArray messages = new JSONArray()
                .put(new JSONObject()
                        .put("role", "user")
                        .put("content", contentArray));

        body.put("messages", messages);

        if (webSearch)
            body.put("tools", new JSONArray()
                    .put(new JSONObject()
                            .put("type", "web_search_20250305")
                            .put("name", "web_search")));
        return body;
    }

    /**
     * Detects the MIME media type from an image file path based on its extension.
     *
     * @param imagePath The file path of the image
     * @return The media type string (e.g., "image/jpeg"), defaulting to "image/jpeg" if unknown
     */
    private static String detectMediaType(String imagePath) {
        String lower = imagePath.toLowerCase();
        if (lower.endsWith(".png"))
            return "image/png";
        if (lower.endsWith(".gif"))
            return "image/gif";
        if (lower.endsWith(".webp"))
            return "image/webp";
        // Default covers .jpg and .jpeg
        return "image/jpeg";
    }
}
