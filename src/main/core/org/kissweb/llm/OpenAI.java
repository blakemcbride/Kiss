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
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Consumer;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import java.nio.file.Files;
import java.nio.file.Paths;

/**
 * Client for interacting with OpenAI's Chat and Embeddings APIs.
 * 
 * <p>This class provides a simple interface for sending chat completions requests to OpenAI's API,
 * supporting both text and image inputs, streaming responses, and embeddings generation.
 * It handles authentication, request construction, and response parsing.</p>
 * 
 * <h2>Features</h2>
 * <ul>
 *   <li>Text and multimodal (text + image) chat completions</li>
 *   <li>Streaming and non-streaming response modes</li>
 *   <li>Multi-turn conversation with tool calling ({@link ToolChat})</li>
 *   <li>Support for reasoning models (o1, o3, etc.) with reasoning effort control</li>
 *   <li>Text embeddings generation</li>
 *   <li>Model listing ({@link #getAvailableModels()})</li>
 *   <li>Configurable generation parameters (temperature, top-p sampling)</li>
 *   <li>Built-in retry logic and timeout handling</li>
 * </ul>
 * 
 * <h2>Basic Usage Example</h2>
 * <pre>{@code
 * // Initialize the client
 * OpenAI ai = new OpenAI("your-api-key", "gpt-4o", false);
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
 * OpenAI ai = new OpenAI(apiKey, "gpt-4o-mini", false);
 * ai.setTemperature(0.9f);  // More creative responses
 * ai.setSampling(0.95f);    // Broader vocabulary selection
 * ai.setImageDetail("high"); // Higher quality image analysis
 * }</pre>
 * 
 * <h2>Reasoning Models</h2>
 * <pre>{@code
 * // For o1, o3, and other reasoning models
 * OpenAI reasoning = new OpenAI(apiKey, "o1-preview", true);
 * reasoning.setReasoningEffort("high"); // More thorough reasoning
 * String result = reasoning.send("Solve this complex problem...");
 * }</pre>
 *
 * <h2>Chat Completions vs. Responses</h2>
 * <p>The provider serves models through two different endpoints: the long-standing
 * chat completions endpoint, and the newer responses endpoint.  Some models are
 * available only on the latter, and answer a chat completions request with an HTTP 404
 * saying so.  By default this class handles that automatically ({@link Api#AUTO}): a
 * request goes to chat completions, and if the provider reports that the model requires
 * the responses endpoint, the same request is transparently re-sent there and the
 * choice is remembered for that model for the life of the JVM.  Callers that know which
 * endpoint they want can pin it with {@link #setApi(Api)}.</p>
 *
 * @author Kiss Web Development Framework
 * @see RestClient
 */
public class OpenAI implements ToolChat {

    private static String OPENAI_URL = "https://api.openai.com/v1/chat/completions";
    private static String OPENAI_RESPONSES_URL = "https://api.openai.com/v1/responses";
    private static String OPENAI_MODELS_URL = "https://api.openai.com/v1/models";

    /**
     * Which of the provider's two APIs a request is sent to.
     *
     * @see #setApi(Api)
     */
    public enum Api {
        /** Use chat completions, falling back to responses when the model requires it (default). */
        AUTO,
        /** Always use the chat completions endpoint. */
        CHAT_COMPLETIONS,
        /** Always use the responses endpoint. */
        RESPONSES
    }

    /** Models the provider has told us are served only by the responses endpoint. */
    private static final Set<String> RESPONSES_ONLY_MODELS = ConcurrentHashMap.newKeySet();

    /** Models that chat completions serves only without tools; send() is not affected. */
    private static final Set<String> RESPONSES_FOR_TOOLS_MODELS = ConcurrentHashMap.newKeySet();

    private final String apiKey; // Your API key
    private final String url;    // Per-instance chat completions URL, or null to use the static default
    private final String model; // e.g. "gpt-4o"
    private final boolean reasoningModel; // true if model supports the "reasoning_effort" field

    private float temperature = 0.7f; // Generation randomness
    private float topP = 0.7f; // Nucleus sampling
    private String reasoningEffort = "medium"; // Extra signal for reasoning models
    private String imageDetail = "auto"; // "low", "high", "auto"
    private Api api = Api.AUTO; // Which endpoint to use
    private boolean webSearch = false; // When true, the web_search tool is offered (responses endpoint)

    private JSONObject lastResponse; // Full JSON of last non-stream call
    private int lastHttpStatus;      // HTTP status of the last streaming call
    private String lastErrorBody;    // Raw error body of the last failed call, else null
    private final RestClient restClient; // Re‑used HTTP helper



    /**
     * Overrides the OpenAI Chat Completions endpoint URL used by this class.
     *
     * <p>This is a global setting: changing the URL affects all current and future
     * {@link OpenAI} instances created in this JVM, except those constructed with their own
     * URL via {@link #OpenAI(String, String, boolean, String)}.</p>
     *
     * <p>This is a JVM-global setting. A multi-tenant application that needs a different
     * endpoint per client instance should use the constructor overload that takes a URL
     * instead; that value is held by the instance and does not touch this default.</p>
     *
     * <p>This is primarily intended for testing, proxies, gateways, or OpenAI-compatible
     * endpoints.</p>
     *
     * @param url the full URL to use for chat completion requests (for example,
     *            {@code https://api.openai.com/v1/chat/completions})
     */
    public static void setUrl(String url) {
        OPENAI_URL = url;
    }

    /**
     * Overrides the Responses endpoint URL used by this class.
     *
     * <p>This is a global setting: changing the URL affects all current and future
     * {@link OpenAI} instances created in this JVM.</p>
     *
     * <p>This is primarily intended for testing, proxies, gateways, or compatible
     * endpoints.</p>
     *
     * @param url the full URL to use for responses requests (for example,
     *            {@code https://api.openai.com/v1/responses})
     */
    public static void setResponsesUrl(String url) {
        OPENAI_RESPONSES_URL = url;
    }

    /**
     * Overrides the OpenAI Models endpoint URL used by {@link #getAvailableModels()}.
     *
     * <p>This is a global setting: changing the URL affects all current and future
     * {@link OpenAI} instances created in this JVM.</p>
     *
     * <p>This is primarily intended for testing, proxies, gateways, or OpenAI-compatible
     * endpoints.</p>
     *
     * @param url the full URL to use for model-listing requests (for example,
     *            {@code https://api.openai.com/v1/models})
     */
    public static void setModelsUrl(String url) {
        OPENAI_MODELS_URL = url;
    }

    /**
     * Creates a new OpenAI client instance.
     * 
     * @param apiKey         Your OpenAI API key for authentication
     * @param model          The model identifier (e.g., "gpt-4o", "gpt-4o-mini", "o1-preview")
     * @param reasoningModel {@code true} if the model supports reasoning_effort parameter
     *                       (e.g., o1, o3 models), {@code false} for standard models
     * @throws NullPointerException if apiKey or model is null
     */
    public OpenAI(String apiKey, String model, boolean reasoningModel) {
        this(apiKey, model, reasoningModel, null);
    }

    /**
     * Creates a new OpenAI client instance that sends its requests to its own endpoint URL.
     *
     * <p>This is the per-instance alternative to the JVM-global {@link #setUrl(String)} and
     * is intended for multi-tenant use, where each client instance must have its own endpoint
     * without affecting any other instance. The URL is held by this instance only.</p>
     *
     * <p>Only the chat completions URL is per-instance; the Responses and Models URLs remain
     * governed by {@link #setResponsesUrl(String)} and {@link #setModelsUrl(String)}.</p>
     *
     * @param apiKey         Your OpenAI API key for authentication
     * @param model          The model identifier (e.g., "gpt-4o")
     * @param reasoningModel {@code true} if the model supports reasoning_effort parameter
     * @param url            The full chat completions URL for this instance, or {@code null} or
     *                       blank to use the class-wide default governed by {@link #setUrl(String)}
     * @throws NullPointerException if apiKey or model is null
     */
    public OpenAI(String apiKey, String model, boolean reasoningModel, String url) {
        this.url = (url == null || url.trim().isEmpty()) ? null : url.trim();
        this.apiKey = apiKey;
        this.model = model;
        this.reasoningModel = reasoningModel;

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
     * @param temperature Value between 0.0 and 2.0 (default: 0.7)
     *                    <ul>
     *                      <li>0.0-0.3: Very focused, deterministic responses</li>
     *                      <li>0.4-0.7: Balanced creativity and coherence</li>
     *                      <li>0.8-1.0: More creative and varied responses</li>
     *                      <li>1.1-2.0: Highly creative but potentially less coherent</li>
     *                    </ul>
     * @throws IllegalArgumentException if temperature is negative
     */
    public void setTemperature(float temperature) {
        this.temperature = temperature;
    }

    /**
     * Sets the top-p (nucleus) sampling parameter.
     * 
     * <p>Top-p sampling considers the smallest set of tokens whose cumulative
     * probability exceeds the specified value. This provides an alternative
     * to temperature for controlling randomness.</p>
     * 
     * @param topP Value between 0.0 and 1.0 (default: 0.7)
     *             <ul>
     *               <li>0.1: Only very likely tokens</li>
     *               <li>0.5: Moderately likely tokens</li>
     *               <li>0.9: Wide range of tokens</li>
     *               <li>1.0: Consider all tokens</li>
     *             </ul>
     */
    public void setSampling(float topP) {
        this.topP = topP;
    }

    /**
     * Sets the reasoning effort level for reasoning models.
     * 
     * <p>This parameter is only used by reasoning models (o1, o3, etc.) to control
     * how much computational effort should be spent on reasoning through the problem.</p>
     * 
     * @param effort The reasoning effort level:
     *               <ul>
     *                 <li>"low" - Quick reasoning, faster responses</li>
     *                 <li>"medium" - Balanced reasoning and speed (default)</li>
     *                 <li>"high" - Thorough reasoning, slower but more accurate</li>
     *               </ul>
     * @throws IllegalArgumentException if effort is not "low", "medium", or "high"
     */
    public void setReasoningEffort(String effort) {
        this.reasoningEffort = effort;
    }

    /**
     * Sets the detail level for image analysis.
     * 
     * <p>Controls how the model processes images. Higher detail levels provide
     * better accuracy but consume more tokens and may be slower.</p>
     * 
     * @param detail The image processing detail level:
     *               <ul>
     *                 <li>"low" - Faster processing, lower token usage, 512x512px</li>
     *                 <li>"high" - Better accuracy, higher token usage, up to 2048x2048px</li>
     *                 <li>"auto" - Model automatically chooses based on image (default)</li>
     *               </ul>
     */
    public void setImageDetail(String detail) {
        this.imageDetail = detail;
    }

    /**
     * Selects which of the provider's two APIs this instance sends requests to.
     *
     * <p>The default, {@link Api#AUTO}, needs no configuration: requests go to the chat
     * completions endpoint, and when the provider answers that the model is served only
     * by the responses endpoint, the request is transparently re-sent there and that
     * model is remembered so later requests go straight to it.  Pin the value only when
     * a particular endpoint is required (for example, when pointing this class at a
     * gateway that implements just one of them).</p>
     *
     * @param api the API to use; {@code null} is treated as {@link Api#AUTO}
     */
    public void setApi(Api api) {
        this.api = api == null ? Api.AUTO : api;
    }

    /**
     * Enables or disables the provider's built-in web search tool (off by default).
     *
     * <p>Web search is a feature of the responses endpoint, so when enabled the request is
     * always sent there, regardless of the model and of {@link #setApi(Api)}, with
     * {@code "tools": [{"type": "web_search"}]}. When disabled, routing and request bodies are
     * unchanged. If the account or model does not support web search (for example a reasoning
     * model run at minimal effort) the provider's HTTP error is thrown as usual; there is no
     * retry without the tool. Searches are billed by the provider in addition to tokens.</p>
     *
     * @param webSearch {@code true} to allow web search
     */
    public void setWebSearch(boolean webSearch) {
        this.webSearch = webSearch;
    }

    /* ----------------------------------------------------------------------
     * Public helpers – ONE send, ONE stream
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
     * @throws java.lang.IllegalArgumentException if the image format is not supported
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
     * @param onDone    Callback invoked when the response is complete
     * @throws Exception if the API request fails, the image cannot be read, or streaming fails
     * @throws NullPointerException if query, onToken, or onDone is null
     * @see #stream(String, Consumer, Runnable) for text-only streaming
     * @see #setApi(Api) for choosing the endpoint explicitly
     */
    public void stream(String query,
                       String imagePath,
                       Consumer<String> onToken,
                       Runnable onDone) throws Exception {

        Api use = api;
        if (webSearch)
            use = Api.RESPONSES; // web_search is a responses-endpoint tool
        else if (use == Api.AUTO)
            use = isResponsesOnlyModel(model) ? Api.RESPONSES : Api.CHAT_COMPLETIONS;

        if (use == Api.RESPONSES) {
            streamResponses(query, imagePath, onToken, onDone);
            return;
        }

        try {
            streamChatCompletions(query, imagePath, onToken, onDone);
        } catch (Exception e) {
            if (api != Api.AUTO  ||  !isResponsesRequiredError(lastHttpStatus, lastErrorBody))
                throw e;
            // The provider says the model is not served by chat completions.  Nothing has
            // been delivered to the caller yet (the failure is the HTTP status of the
            // request itself), so the call can simply be re-sent to the other endpoint.
            // This happens at most once per call: a failure of the responses request
            // propagates as is (for example, when the model simply does not exist).
            streamResponses(query, imagePath, onToken, onDone);
            // Remember only after the responses endpoint has actually served the model, so
            // an unknown model is never misclassified and later calls skip the extra trip.
            if (model != null)
                RESPONSES_ONLY_MODELS.add(model);
        }
    }

    /**
     * Whether a model is known up front to be served only by the responses endpoint:
     * either the provider already told us so during this JVM's life, or its id ends in
     * {@code -pro} (the provider's convention for its extended-reasoning models, such as
     * {@code o1-pro} and {@code gpt-5-pro}, none of which are served by chat completions).
     *
     * @param model the model id, may be {@code null}
     * @return {@code true} if requests should go straight to the responses endpoint
     */
    static boolean isResponsesOnlyModel(String model) {
        if (model == null)
            return false;
        return RESPONSES_ONLY_MODELS.contains(model)  ||  isProModel(model);
    }

    /** Whether the model id ends in {@code -pro}, the provider's extended-reasoning family. */
    static boolean isProModel(String model) {
        return model != null  &&  model.toLowerCase().endsWith("-pro");
    }

    /**
     * Whether a failed chat completions request failed because the model is served only by
     * the responses endpoint.  The provider reports this as an HTTP 404 and has worded the
     * body differently over time, so any of these qualifies: the body names the
     * {@code /responses} endpoint; its message says the model "is not a chat model"; or its
     * error {@code param} is {@code "model"} (other than the plain unknown-model case,
     * code {@code model_not_found}, which a different endpoint cannot cure).
     *
     * <p>Any other status, or a 404 that names none of these, is not eligible.</p>
     *
     * @param status the HTTP status of the failed request
     * @param body   the raw error body, may be {@code null}
     * @return {@code true} if the request should be re-sent to the responses endpoint
     */
    static boolean isResponsesRequiredError(int status, String body) {
        if (status != 404  ||  body == null)
            return false;
        if (body.contains("/responses"))
            return true;
        try {
            JSONObject json = new JSONObject(body);
            JSONObject err = json.has("error") && !json.isNull("error") ? json.getJSONObject("error") : json;
            String message = err.has("message") && !err.isNull("message") ? err.getString("message") : "";
            if (message.toLowerCase().contains("not a chat model"))
                return true;
            String code = err.has("code") && !err.isNull("code") ? err.getString("code") : "";
            String param = err.has("param") && !err.isNull("param") ? err.getString("param") : "";
            return "model".equals(param)  &&  !"model_not_found".equals(code);
        } catch (Exception e) {
            return body.toLowerCase().contains("not a chat model"); // not JSON
        }
    }

    /**
     * Streams a request through the chat completions endpoint.
     *
     * @param query     the text prompt
     * @param imagePath optional path to an image file to include, or {@code null}
     * @param onToken   callback invoked for each response token
     * @param onDone    callback invoked when the response is complete
     * @throws Exception if the request fails, the image cannot be read, or streaming fails
     */
    private void streamChatCompletions(String query,
                                       String imagePath,
                                       Consumer<String> onToken,
                                       Runnable onDone) throws Exception {

        JSONObject body = buildChatBody(query, imagePath);

        HttpRequest req = HttpRequest.newBuilder(URI.create(url != null ? url : OPENAI_URL))
                .header("Authorization", "Bearer " + apiKey)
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
            throw new Exception("OpenAI request failed with HTTP " + lastHttpStatus + ": " + lastErrorBody);
        }

        final boolean[] doneFired = {false};

        resp.body()
                .filter(line -> line.startsWith("data: "))
                .map(line -> line.substring(6).trim())
                .forEach(payload -> {
                    if ("[DONE]".equals(payload)) {
                        if (!doneFired[0]) {
                            doneFired[0] = true;
                            onDone.run();
                        }
                        return;
                    }
                    if (payload.startsWith("{")) {
                        JSONObject chunk = new JSONObject(payload);
                        if (chunk.has("error")) {
                            // A failure can also be reported mid-stream as an SSE error event
                            lastErrorBody = chunk.getJSONObject("error").toString();
                            throw new RuntimeException("OpenAI returned an error: " + lastErrorBody);
                        }
                        JSONArray choices = chunk.has("choices") ? chunk.getJSONArray("choices") : null;
                        if (choices == null || choices.length() == 0)
                            return; // e.g. a final usage-only chunk
                        JSONObject delta = choices.getJSONObject(0).getJSONObject("delta");
                        if (delta.has("content") && !delta.isNull("content"))
                            onToken.accept(delta.getString("content"));
                    }
                });

// Ensure onDone is always called even if the [DONE] sentinel was not received
        if (!doneFired[0])
            onDone.run();
    }

    /**
     * Streams a request through the responses endpoint.
     *
     * <p>The responses endpoint reports its progress as a sequence of typed events rather
     * than as message deltas; only the output-text deltas are passed to {@code onToken},
     * so callers see the same token stream either endpoint is used.</p>
     *
     * @param query     the text prompt
     * @param imagePath optional path to an image file to include, or {@code null}
     * @param onToken   callback invoked for each response token
     * @param onDone    callback invoked when the response is complete
     * @throws Exception if the request fails, the image cannot be read, or streaming fails
     */
    private void streamResponses(String query,
                                 String imagePath,
                                 Consumer<String> onToken,
                                 Runnable onDone) throws Exception {

        JSONObject body = buildResponsesBody(query, imagePath);

        HttpRequest req = HttpRequest.newBuilder(URI.create(OPENAI_RESPONSES_URL))
                .header("Authorization", "Bearer " + apiKey)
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
            throw new Exception("OpenAI request failed with HTTP " + lastHttpStatus + ": " + lastErrorBody);
        }

        final boolean[] doneFired = {false};

        resp.body()
                .filter(line -> line.startsWith("data: "))
                .map(line -> line.substring(6).trim())
                .forEach(payload -> {
                    if ("[DONE]".equals(payload)) {
                        if (!doneFired[0]) {
                            doneFired[0] = true;
                            onDone.run();
                        }
                        return;
                    }
                    if (!payload.startsWith("{"))
                        return;
                    JSONObject event = new JSONObject(payload);
                    String type = event.getString("type", "");
                    switch (type) {
                        case "response.output_text.delta":
                            if (event.has("delta") && !event.isNull("delta"))
                                onToken.accept(event.getString("delta"));
                            break;
                        case "response.completed":
                        case "response.incomplete":
                            // Incomplete means the answer was cut short (for example by a
                            // token limit); whatever was produced has already been delivered.
                            if (!doneFired[0]) {
                                doneFired[0] = true;
                                onDone.run();
                            }
                            break;
                        case "response.failed":
                        case "error":
                            // A failure can also be reported mid-stream as an SSE error event
                            lastErrorBody = payload;
                            throw new RuntimeException("OpenAI returned an error: " + lastErrorBody);
                        default:
                            break; // progress events carrying nothing the caller needs
                    }
                });

// Ensure onDone is always called even if no completion event was received
        if (!doneFired[0])
            onDone.run();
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

    private static final String CHAT_FORMAT = "openai-chat";
    private static final String RESPONSES_FORMAT = "openai-responses";

    /**
     * {@inheritDoc}
     *
     * <p>Not streamed; the default timeout is 10 minutes.  The endpoint is chosen as for
     * {@link #send(String)}: {@link #setApi(Api)}, the responses endpoint whenever web search is
     * on, and in {@link Api#AUTO} the same fallback from chat completions to responses.  In
     * {@code AUTO} a request with tools also falls back when chat completions rejects it with an
     * HTTP 400 naming {@code /v1/responses}; that is remembered for calls with tools only.
     * Reasoning effort or temperature and top-p are sent as for {@code send}.  Responses output
     * items, reasoning items included, are kept and sent back unchanged.  Function tools are
     * declared non-strict, so any JSON Schema is accepted.</p>
     */
    @Override
    public Reply chat(Conversation conversation, List<Tool> tools, Duration timeout) throws Exception {
        long deadline = ChatHttp.deadline(timeout, Duration.ofMinutes(10));
        boolean hasTools = tools != null && !tools.isEmpty();
        lastHttpStatus = 0;
        lastErrorBody = null;
        lastResponse = null;

        Api use = api;
        if (webSearch)
            use = Api.RESPONSES;
        else if (use == Api.AUTO)
            use = isResponsesOnlyModel(model) || hasTools && model != null && RESPONSES_FOR_TOOLS_MODELS.contains(model)
                    ? Api.RESPONSES : Api.CHAT_COMPLETIONS;

        if (use == Api.RESPONSES)
            return chatResponses(conversation, tools, deadline);

        try {
            return chatCompletions(conversation, tools, deadline);
        } catch (Exception e) {
            if (api != Api.AUTO)
                throw e;
            boolean modelNeedsIt = isResponsesRequiredError(lastHttpStatus, lastErrorBody);
            if (!modelNeedsIt && !(hasTools && lastHttpStatus == 400 && lastErrorBody.contains("/v1/responses")))
                throw e;
            Reply reply = chatResponses(conversation, tools, deadline);
            if (model != null)
                (modelNeedsIt ? RESPONSES_ONLY_MODELS : RESPONSES_FOR_TOOLS_MODELS).add(model);
            return reply;
        }
    }

    private JSONObject chatPost(String endpoint, JSONObject body, List<Tool> tools, long deadline) throws Exception {
        lastHttpStatus = 0;
        lastErrorBody = null;
        HttpResponse<String> resp = ChatHttp.post(
                HttpRequest.newBuilder(URI.create(endpoint)).header("Authorization", "Bearer " + apiKey),
                body, deadline);
        lastHttpStatus = resp.statusCode();
        if (lastHttpStatus / 100 != 2) {
            lastErrorBody = resp.body();
            throw ChatHttp.failure("OpenAI", lastHttpStatus, lastErrorBody, tools);
        }
        lastResponse = new JSONObject(resp.body());
        return lastResponse;
    }

    private Reply chatCompletions(Conversation conversation, List<Tool> tools, long deadline) throws Exception {
        JSONObject body = new JSONObject().put("model", model);
        if (reasoningModel)
            body.put("reasoning_effort", reasoningEffort);
        else
            body.put("temperature", temperature)
                    .put("top_p", topP);
        body.put("messages", chatCompletionsMessages(conversation, CHAT_FORMAT));
        if (tools != null && !tools.isEmpty())
            body.put("tools", chatCompletionsTools(tools));

        JSONObject json = chatPost(url != null ? url : OPENAI_URL, body, tools, deadline);
        JSONObject choice = json.getJSONArray("choices").getJSONObject(0);
        JSONObject message = choice.getJSONObject("message");
        // Only the members a request accepts are sent back
        JSONObject state = new JSONObject().put("role", "assistant");
        if (!message.isNull("content"))
            state.put("content", message.getString("content"));
        if (!message.isNull("tool_calls"))
            state.put("tool_calls", message.getJSONArray("tool_calls"));
        return chatCompletionsReply(CHAT_FORMAT, json, choice, state);
    }

    /* The chat completions wire format, shared with OpenRouter which speaks it too. */

    static JSONArray chatCompletionsTools(List<Tool> tools) {
        JSONArray array = new JSONArray();
        for (Tool tool : tools)
            array.put(new JSONObject()
                    .put("type", "function")
                    .put("function", new JSONObject()
                            .put("name", tool.getName())
                            .put("description", tool.getDescription())
                            .put("parameters", tool.getInputSchema())));
        return array;
    }

    static JSONArray chatCompletionsMessages(Conversation conversation, String format) {
        JSONArray messages = new JSONArray();
        String system = conversation.getSystemPrompt();
        if (system != null && !system.isEmpty())
            messages.put(new JSONObject().put("role", "system").put("content", system));
        for (Conversation.Turn turn : conversation.turns())
            switch (turn.role) {
                case USER -> messages.put(new JSONObject().put("role", "user").put("content", turn.text));
                case TOOL_RESULT -> messages.put(new JSONObject()
                        .put("role", "tool")
                        .put("tool_call_id", turn.call.getId())
                        .put("content", turn.error ? "Error: " + turn.text : turn.text));
                case ASSISTANT -> {
                    if (turn.state != null && format.equals(turn.format)) {
                        messages.put((JSONObject) turn.state);
                        break;
                    }
                    JSONObject message = new JSONObject().put("role", "assistant").put("content", turn.text);
                    if (!turn.calls.isEmpty()) {
                        JSONArray calls = new JSONArray();
                        for (ToolCall call : turn.calls)
                            calls.put(new JSONObject()
                                    .put("id", call.getId())
                                    .put("type", "function")
                                    .put("function", new JSONObject()
                                            .put("name", call.getName())
                                            .put("arguments", call.getArguments().toString())));
                        message.put("tool_calls", calls);
                    }
                    messages.put(message);
                }
            }
        return messages;
    }

    /** Read a chat completions response; "state" is what will be sent back for this turn. */
    static Reply chatCompletionsReply(String format, JSONObject json, JSONObject choice, JSONObject state) {
        JSONObject message = choice.getJSONObject("message");
        String text = message.getString("content", "");
        String refusal = message.getString("refusal", "");
        List<ToolCall> calls = new ArrayList<>();
        JSONArray toolCalls = message.getJSONArray("tool_calls", true);
        for (int i = 0; i < toolCalls.length(); i++) {
            JSONObject call = toolCalls.getJSONObject(i);
            // The result must name the same id, so one is written into the call if the server sent none
            if (call.getString("id", "").isEmpty())
                call.put("id", "call_" + i + "_" + System.nanoTime());
            JSONObject function = call.getJSONObject("function");
            calls.add(ToolCall.fromText(call.getString("id"), function.getString("name"),
                    function.isNull("arguments") ? null : function.get("arguments").toString()));
        }
        String finish = choice.getString("finish_reason", "stop");
        Reply.StopReason reason;
        if ("length".equals(finish))
            reason = Reply.StopReason.LENGTH;
        else if ("content_filter".equals(finish) || !refusal.isEmpty())
            reason = Reply.StopReason.REFUSED;
        else
            reason = Reply.StopReason.FINISHED;   // becomes WANTS_TOOLS when there are calls
        JSONObject usage = json.getJSONObject("usage");
        return new Reply(format, state, text.isEmpty() ? refusal : text, calls, reason,
                usage == null ? null : usage.getInt("prompt_tokens"),
                usage == null ? null : usage.getInt("completion_tokens"));
    }

    private Reply chatResponses(Conversation conversation, List<Tool> tools, long deadline) throws Exception {
        JSONObject body = new JSONObject().put("model", model);
        String system = conversation.getSystemPrompt();
        if (system != null && !system.isEmpty())
            body.put("instructions", system);
        if (reasoningModel) {
            body.put("reasoning", new JSONObject().put("effort", reasoningEffort));
            // Lets reasoning items be replayed by an account that does not store responses
            body.put("include", new JSONArray().put("reasoning.encrypted_content"));
        } else if (!isProModel(model))
            body.put("temperature", temperature)
                    .put("top_p", topP);
        body.put("input", responsesInput(conversation));
        JSONArray toolArray = new JSONArray();
        if (tools != null)
            for (Tool tool : tools)
                toolArray.put(new JSONObject()
                        .put("type", "function")
                        .put("name", tool.getName())
                        .put("description", tool.getDescription())
                        .put("parameters", tool.getInputSchema())
                        .put("strict", false));   // the default would rewrite optional parameters as required
        if (webSearch)
            toolArray.put(new JSONObject().put("type", "web_search"));
        if (toolArray.length() > 0)
            body.put("tools", toolArray);

        JSONObject json = chatPost(OPENAI_RESPONSES_URL, body, tools, deadline);
        String status = json.getString("status", "completed");
        if ("failed".equals(status) || !json.isNull("error")) {
            lastErrorBody = json.toString();
            throw new Exception("OpenAI returned an error: " + lastErrorBody);
        }
        StringBuilder text = new StringBuilder();
        StringBuilder refusal = new StringBuilder();
        List<ToolCall> calls = new ArrayList<>();
        JSONArray output = json.getJSONArray("output", true);
        for (int i = 0; i < output.length(); i++) {
            JSONObject item = output.getJSONObject(i);
            String type = item.getString("type", "");
            if ("function_call".equals(type))
                calls.add(ToolCall.fromText(item.getString("call_id"), item.getString("name"), item.getString("arguments")));
            else if ("message".equals(type)) {
                JSONArray content = item.getJSONArray("content", true);
                for (int j = 0; j < content.length(); j++) {
                    JSONObject part = content.getJSONObject(j);
                    if ("output_text".equals(part.getString("type", "")))
                        text.append(part.getString("text", ""));
                    else if ("refusal".equals(part.getString("type", "")))
                        refusal.append(part.getString("refusal", ""));
                }
            }
        }
        Reply.StopReason reason = Reply.StopReason.FINISHED;   // becomes WANTS_TOOLS when there are calls
        if ("incomplete".equals(status)) {
            JSONObject details = json.getJSONObject("incomplete_details");
            reason = details != null && "content_filter".equals(details.getString("reason"))
                    ? Reply.StopReason.REFUSED : Reply.StopReason.LENGTH;
        } else if (refusal.length() > 0)
            reason = Reply.StopReason.REFUSED;
        JSONObject usage = json.getJSONObject("usage");
        return new Reply(RESPONSES_FORMAT, output, text.length() > 0 ? text.toString() : refusal.toString(), calls, reason,
                usage == null ? null : usage.getInt("input_tokens"),
                usage == null ? null : usage.getInt("output_tokens"));
    }

    private static JSONArray responsesInput(Conversation conversation) {
        JSONArray input = new JSONArray();
        for (Conversation.Turn turn : conversation.turns())
            switch (turn.role) {
                case USER -> input.put(new JSONObject()
                        .put("role", "user")
                        .put("content", new JSONArray()
                                .put(new JSONObject().put("type", "input_text").put("text", turn.text))));
                case TOOL_RESULT -> input.put(new JSONObject()
                        .put("type", "function_call_output")
                        .put("call_id", turn.call.getId())
                        .put("output", turn.error ? "Error: " + turn.text : turn.text));
                case ASSISTANT -> {
                    if (turn.state != null && RESPONSES_FORMAT.equals(turn.format)) {
                        JSONArray items = (JSONArray) turn.state;
                        for (int i = 0; i < items.length(); i++)
                            input.put(items.getJSONObject(i));
                        break;
                    }
                    if (!turn.text.isEmpty())
                        input.put(new JSONObject().put("role", "assistant").put("content", turn.text));
                    for (ToolCall call : turn.calls)
                        input.put(new JSONObject()
                                .put("type", "function_call")
                                .put("call_id", call.getId())
                                .put("name", call.getName())
                                .put("arguments", call.getArguments().toString()));
                }
            }
        return input;
    }

    /* ----------------------------------------------------------------------
     * Embeddings API
     * ---------------------------------------------------------------------- */

    /**
     * Generates embedding vectors for the given text.
     * 
     * <p>Embeddings are numerical representations of text that capture semantic meaning.
     * They are useful for similarity comparisons, clustering, search, and classification tasks.</p>
     * 
     * <b>Common Use Cases:</b>
     * <ul>
     *   <li>Semantic search - Find similar documents or passages</li>
     *   <li>Clustering - Group related texts together</li>
     *   <li>Recommendations - Find similar items based on descriptions</li>
     *   <li>Anomaly detection - Identify outliers in text data</li>
     * </ul>
     * 
     * <b>Example Usage:</b>
     * <pre>{@code
     * OpenAI ai = new OpenAI(apiKey, "text-embedding-3-small", false);
     * 
     * // Get embeddings for two texts
     * double[] embedding1 = ai.getEmbeddings("The weather is sunny today");
     * double[] embedding2 = ai.getEmbeddings("Today is a bright and clear day");
     * 
     * // Calculate cosine similarity
     * double similarity = cosineSimilarity(embedding1, embedding2);
     * System.out.println("Similarity: " + similarity); // High similarity expected
     * }</pre>
     * 
     * @param text The input text to generate embeddings for. Maximum length varies by model
     *             (8,191 tokens for text-embedding-3-small/large).
     * @return An array of doubles representing the embedding vector. The dimensionality
     *         depends on the model (1,536 for text-embedding-3-small, 3,072 for text-embedding-3-large)
     * @throws Exception if the API request fails, text is too long, or response cannot be parsed
     * @throws IllegalArgumentException if text is null or empty
     * @throws RuntimeException if the embeddings array is empty or malformed
     */
    public double[] getEmbeddings(String text) throws Exception {
        lastHttpStatus = 0;
        lastErrorBody = null;

        JSONObject request = new JSONObject()
                .put("input", text)
                .put("model", model);

        JSONObject headers = new JSONObject()
                .put("Content-Type", "application/json")
                .put("Authorization", "Bearer " + apiKey);

        lastResponse = restClient.jsonCall("POST", "https://api.openai.com/v1/embeddings", request.toString(), headers);

        JSONArray arr = lastResponse.getJSONArray("data").getJSONObject(0).getJSONArray("embedding");
        double[] result = new double[arr.length()];
        for (int i = 0; i < arr.length(); i++) result[i] = arr.getDouble(i);
        return result;
    }

    /* ----------------------------------------------------------------------
     * Model listing
     * ---------------------------------------------------------------------- */

    /**
     * Returns a list of models currently available from the OpenAI API.
     *
     * <p>Calls the Models API ({@code GET /v1/models}) and returns every model id
     * exactly as reported, in the order the provider lists them (no filtering or
     * sorting is applied).</p>
     *
     * <p>This call does not depend on the model configured in the constructor, so it
     * works even when this instance was constructed with a {@code null} or placeholder
     * model name.</p>
     *
     * @return the list of model ids reported by OpenAI
     * @throws Exception if the API request fails or the response cannot be parsed
     */
    public List<String> getAvailableModels() throws Exception {
        lastHttpStatus = 0;
        lastErrorBody = null;

        JSONObject headers = new JSONObject()
                .put("Authorization", "Bearer " + apiKey);

        JSONObject json = restClient.jsonCall("GET", OPENAI_MODELS_URL, (String) null, headers);
        lastHttpStatus = restClient.getResponseCode();
        if (lastHttpStatus / 100 != 2) {
            lastErrorBody = restClient.getResponseString();
            throw new Exception("OpenAI request failed with HTTP " + lastHttpStatus + ": " + lastErrorBody);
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
     * <p>Useful for debugging or accessing additional metadata not included in the
     * simplified response. Returns {@code null} for streaming calls or if no
     * non-streaming call has been made yet.</p>
     * 
     * <b>Response Structure Example:</b>
     * <pre>{@code
     * {
     *   "id": "chatcmpl-...",
     *   "object": "chat.completion",
     *   "created": 1234567890,
     *   "model": "gpt-4o",
     *   "usage": {
     *     "prompt_tokens": 25,
     *     "completion_tokens": 50,
     *     "total_tokens": 75
     *   },
     *   "choices": [...]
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
     *   <li>503 - Service temporarily unavailable</li>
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
     * Builds the JSON request body for chat completion API calls.
     * 
     * <p>Constructs a properly formatted request including model selection,
     * generation parameters, and message content with optional image data.</p>
     * 
     * @param query     The user's text prompt
     * @param imagePath Optional path to an image file to include
     * @return A JSONObject containing the complete request body
     * @throws Exception if image file cannot be read or encoded
     */
    private JSONObject buildChatBody(String query,
                                     String imagePath) throws Exception {
        JSONObject body = new JSONObject()
                .put("model", model)
                .put("stream", true);

        if (reasoningModel) {
            body.put("reasoning_effort", reasoningEffort);
        } else {
            body.put("temperature", temperature)
                    .put("top_p", topP);
        }

// Assemble user message content
        JSONArray contentArray = new JSONArray()
                .put(new JSONObject()
                        .put("type", "text")
                        .put("text", query));

        if (imagePath != null) {
            JSONObject imageObj = new JSONObject().put("url", imageDataUrl(imagePath));
            if (imageDetail != null && !imageDetail.isEmpty()) {
                imageObj.put("detail", imageDetail); // Only include if caller supplied
            }

            contentArray.put(new JSONObject()
                    .put("type", "image_url")
                    .put("image_url", imageObj));
        }

        JSONArray messages = new JSONArray()
                .put(new JSONObject()
                        .put("role", "system")
                        .put("content", "You are a helpful assistant."))
                .put(new JSONObject()
                        .put("role", "user")
                        .put("content", contentArray));

        body.put("messages", messages);
        return body;
    }

    /**
     * Builds the JSON request body for responses endpoint calls.
     *
     * <p>Carries the same content as {@link #buildChatBody} in the shape that endpoint
     * expects: the system message becomes the top-level instructions, the prompt becomes
     * typed input content, and the reasoning effort moves into its own object.</p>
     *
     * @param query     The user's text prompt
     * @param imagePath Optional path to an image file to include
     * @return A JSONObject containing the complete request body
     * @throws Exception if image file cannot be read or encoded
     */
    private JSONObject buildResponsesBody(String query,
                                          String imagePath) throws Exception {
        JSONObject body = new JSONObject()
                .put("model", model)
                .put("stream", true)
                .put("instructions", "You are a helpful assistant.");

        if (reasoningModel) {
            body.put("reasoning", new JSONObject().put("effort", reasoningEffort));
        } else if (!isProModel(model)) {
            // "-pro" models always reason and reject sampling parameters, so nothing is sent
            // for them unless the caller flagged the model as a reasoning model (above).
            body.put("temperature", temperature)
                    .put("top_p", topP);
        }

// Assemble user message content
        JSONArray contentArray = new JSONArray()
                .put(new JSONObject()
                        .put("type", "input_text")
                        .put("text", query));

        if (imagePath != null) {
            JSONObject imageObj = new JSONObject()
                    .put("type", "input_image")
                    .put("image_url", imageDataUrl(imagePath));
            if (imageDetail != null && !imageDetail.isEmpty()) {
                imageObj.put("detail", imageDetail); // Only include if caller supplied
            }
            contentArray.put(imageObj);
        }

        body.put("input", new JSONArray()
                .put(new JSONObject()
                        .put("role", "user")
                        .put("content", contentArray)));

        if (webSearch)
            body.put("tools", new JSONArray()
                    .put(new JSONObject().put("type", "web_search")));
        return body;
    }

    /**
     * Reads an image file and encodes it as a data URL for inclusion in a request.
     *
     * @param imagePath path to the image file
     * @return the image as a {@code data:} URL
     * @throws Exception if the file cannot be read
     */
    private String imageDataUrl(String imagePath) throws Exception {
        byte[] imageBytes = Files.readAllBytes(Paths.get(imagePath));
        return "data:image/jpeg;base64," + Base64.getEncoder().encodeToString(imageBytes);
    }
}
