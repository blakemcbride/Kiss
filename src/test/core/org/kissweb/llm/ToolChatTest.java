package org.kissweb.llm;

import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.kissweb.json.JSONArray;
import org.kissweb.json.JSONObject;

import java.io.IOException;
import java.io.InputStream;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.net.http.HttpTimeoutException;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.*;

/**
 * No-network tests of {@link ToolChat} in the four clients, against a local fake server.
 */
class ToolChatTest {

    private static final class Request {
        String path;
        String text;
        JSONObject body;
    }

    /** Replies with the queued responses in order and records what was asked. */
    private static final class Fake {
        final HttpServer server;
        final List<Request> requests = new ArrayList<>();
        final ConcurrentLinkedQueue<Object[]> replies = new ConcurrentLinkedQueue<>();

        Fake() throws IOException {
            server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
            server.createContext("/", ex -> {
                Request r = new Request();
                r.path = ex.getRequestURI().getPath();
                r.text = new String(ex.getRequestBody().readAllBytes(), StandardCharsets.UTF_8);
                r.body = new JSONObject(r.text);
                requests.add(r);
                Object[] reply = replies.poll();
                byte[] b = ((String) reply[1]).getBytes(StandardCharsets.UTF_8);
                ex.sendResponseHeaders((Integer) reply[0], b.length);
                ex.getResponseBody().write(b);
                ex.close();
            });
            server.start();
        }

        Fake reply(String body) {
            return reply(200, body);
        }

        Fake reply(int status, String body) {
            replies.add(new Object[]{status, body.replace('\'', '"')});
            return this;
        }

        String url() {
            return "http://127.0.0.1:" + server.getAddress().getPort();
        }

        JSONObject body(int i) {
            return requests.get(i).body;
        }
    }

    private Fake fake;

    private Fake fake() throws IOException {
        fake = new Fake();
        return fake;
    }

    @AfterEach
    void restore() {
        if (fake != null)
            fake.server.stop(0);
        Anthropic.setUrl("https://api.anthropic.com/v1/messages");
        OpenAI.setResponsesUrl("https://api.openai.com/v1/responses");
    }

    private static final List<Tool> TOOLS = List.of(
            new Tool("weather", "Weather of a city",
                    new JSONObject("{\"type\":\"object\",\"properties\":{\"city\":{\"type\":\"string\"}},\"required\":[\"city\"]}")),
            new Tool("clock", "The time", null));

    private static Conversation question() {
        Conversation c = new Conversation("Be brief.");
        c.addUser("Weather?");
        return c;
    }

    /** Record the reply, answer the first call normally and the second with an error. */
    private static void answer(Conversation c, Reply reply) {
        c.add(reply);
        c.addToolResult(reply.getToolCalls().get(0), "sunny");
        c.addToolError(reply.getToolCalls().get(1), "no clock");
    }

    private static void checkCalls(Reply r, String first, String second) {
        assertEquals(Reply.StopReason.WANTS_TOOLS, r.getStopReason());
        assertEquals(2, r.getToolCalls().size());
        assertEquals(first, r.getToolCalls().get(0).getId());
        assertEquals("weather", r.getToolCalls().get(0).getName());
        assertEquals("Paris", r.getToolCalls().get(0).getArguments().getString("city"));
        assertNull(r.getToolCalls().get(0).getArgumentsError());
        assertEquals(second, r.getToolCalls().get(1).getId());
        assertEquals("clock", r.getToolCalls().get(1).getName());
    }

    private static void checkTokens(Reply r, int in, int out) {
        assertEquals(in, r.getInputTokens());
        assertEquals(out, r.getOutputTokens());
    }

    private static void checkHttpError(ToolChat ai, String provider) {
        Exception e = assertThrows(Exception.class, () -> ai.chat(question(), TOOLS));
        assertFalse(e instanceof ToolsNotSupportedException);
        assertTrue(e.getMessage().startsWith(provider + " request failed with HTTP 500: "), e.getMessage());
        assertTrue(e.getMessage().contains("boom"));
    }

    /** JSON as plain maps and lists, so it can be compared by value. */
    private static Object tree(Object json) {
        if (json instanceof JSONObject o) {
            Map<String, Object> map = new TreeMap<>();
            for (String key : o.keySet())
                map.put(key, tree(o.get(key)));
            return map;
        }
        if (json instanceof JSONArray a) {
            List<Object> list = new ArrayList<>();
            for (int i = 0; i < a.length(); i++)
                list.add(tree(a.opt(i)));
            return list;
        }
        return json instanceof Number n ? n.doubleValue() : json;
    }

    private static void same(String expected, JSONObject actual) {
        assertEquals(tree(new JSONObject(expected.replace('\'', '"'))), tree(actual));
    }

    /* ------------------------------ Anthropic ------------------------------ */

    private static final String ANTHROPIC_TOOLS = "{'content':["
            + "{'type':'thinking','thinking':'hm','signature':'SIG'},"
            + "{'type':'text','text':'Looking. '},"
            + "{'type':'tool_use','id':'t1','name':'weather','input':{'city':'Paris'}},"
            + "{'type':'tool_use','id':'t2','name':'clock','input':{}}],"
            + "'stop_reason':'tool_use','usage':{'input_tokens':11,'output_tokens':7}}";

    private Anthropic anthropic() throws IOException {
        return new Anthropic("k", "claude-x", fake().url() + "/v1/messages");
    }

    @Test
    void anthropicRoundTrip() throws Exception {
        Anthropic ai = anthropic();
        fake.reply(ANTHROPIC_TOOLS)
                .reply("{'content':[{'type':'text','text':'Sunny.'}],'stop_reason':'end_turn','usage':{'input_tokens':30,'output_tokens':3}}");
        Conversation c = question();

        Reply r = ai.chat(c, TOOLS);
        assertEquals("Looking. ", r.getText());
        checkCalls(r, "t1", "t2");
        checkTokens(r, 11, 7);
        JSONObject body = fake.body(0);
        assertEquals("claude-x", body.getString("model"));
        assertEquals(4096, body.getInt("max_tokens"));
        assertEquals("Be brief.", body.getString("system"));
        assertFalse(body.has("temperature"));
        assertFalse(body.has("stream"));
        assertEquals(2, body.getJSONArray("tools").length());
        assertEquals("object", body.getJSONArray("tools").getJSONObject(0).getJSONObject("input_schema").getString("type"));

        answer(c, r);
        Reply done = ai.chat(c, TOOLS);
        assertEquals("Sunny.", done.getText());
        assertEquals(Reply.StopReason.FINISHED, done.getStopReason());
        checkTokens(done, 30, 3);
        JSONArray messages = fake.body(1).getJSONArray("messages");
        assertEquals(3, messages.length());
        // thinking block and signature go back unchanged
        assertEquals(tree(new JSONObject(ANTHROPIC_TOOLS.replace('\'', '"')).getJSONArray("content")),
                tree(messages.getJSONObject(1).getJSONArray("content")));
        same("{'role':'user','content':[{'type':'tool_result','tool_use_id':'t1','content':'sunny'},"
                + "{'type':'tool_result','tool_use_id':'t2','content':'no clock','is_error':true}]}",
                messages.getJSONObject(2));
    }

    @Test
    void anthropicStopsAndErrors() throws Exception {
        Anthropic ai = anthropic();
        ai.setMaxTokens(5);
        ai.setTemperature(0.5f);
        ai.setWebSearch(true);
        fake.reply("{'content':[{'type':'text','text':'Par'},{'type':'tool_use','id':'t1','name':'weather','input':{}}],"
                        + "'stop_reason':'max_tokens','usage':{'input_tokens':1,'output_tokens':5}}")
                .reply("{'content':[],'stop_reason':'refusal'}")
                .reply("{'content':[{'type':'text','text':'a'}],'stop_reason':'pause_turn','usage':{'input_tokens':1,'output_tokens':2}}")
                .reply("{'content':[{'type':'text','text':'b'}],'stop_reason':'end_turn','usage':{'input_tokens':3,'output_tokens':4}}")
                .reply(500, "boom");
        Reply r = ai.chat(question(), TOOLS);
        assertEquals(Reply.StopReason.LENGTH, r.getStopReason());
        assertTrue(r.getToolCalls().isEmpty());
        assertEquals(5, fake.body(0).getInt("max_tokens"));
        assertEquals(0.5, fake.body(0).getDouble("temperature"));
        assertEquals("web_search", fake.body(0).getJSONArray("tools").getJSONObject(2).getString("name"));

        r = ai.chat(question(), null);
        assertEquals(Reply.StopReason.REFUSED, r.getStopReason());
        assertNull(r.getInputTokens());

        r = ai.chat(question(), null);
        assertEquals("ab", r.getText());
        checkTokens(r, 4, 6);

        checkHttpError(ai, "Anthropic");
        assertEquals(500, ai.getResponseCode());
    }

    /* ------------------------------ OpenAI chat completions ------------------------------ */

    private static final String CHAT_TOOLS = "{'choices':[{'finish_reason':'tool_calls','message':{'role':'assistant','content':null,"
            + "'refusal':null,'annotations':[],'reasoning_details':[{'type':'reasoning.encrypted','data':'ENC'}],'tool_calls':["
            + "{'id':'c1','type':'function','function':{'name':'weather','arguments':'{\\'city\\':\\'Paris\\'}'}},"
            + "{'id':'c2','type':'function','function':{'name':'clock','arguments':'{}'}}]}}],"
            + "'usage':{'prompt_tokens':12,'completion_tokens':8}}";
    private static final String CHAT_DONE = "{'choices':[{'finish_reason':'stop','message':{'role':'assistant','content':'Sunny.'}}],"
            + "'usage':{'prompt_tokens':20,'completion_tokens':2}}";

    private static void checkChatMessages(JSONArray messages) {
        assertEquals(5, messages.length());
        assertEquals("system", messages.getJSONObject(0).getString("role"));
        JSONArray calls = messages.getJSONObject(2).getJSONArray("tool_calls");
        assertEquals("c1", calls.getJSONObject(0).getString("id"));
        assertEquals("{\"city\":\"Paris\"}", calls.getJSONObject(0).getJSONObject("function").getString("arguments"));
        same("{'role':'tool','tool_call_id':'c1','content':'sunny'}", messages.getJSONObject(3));
        same("{'role':'tool','tool_call_id':'c2','content':'Error: no clock'}", messages.getJSONObject(4));
    }

    @Test
    void openAIChatRoundTrip() throws Exception {
        OpenAI ai = new OpenAI("k", "gpt-chat", false, fake().url() + "/v1/chat/completions");
        fake.reply(CHAT_TOOLS).reply(CHAT_DONE);
        Conversation c = question();
        Reply r = ai.chat(c, TOOLS);
        checkCalls(r, "c1", "c2");
        checkTokens(r, 12, 8);
        JSONObject body = fake.body(0);
        assertEquals("function", body.getJSONArray("tools").getJSONObject(0).getString("type"));
        assertEquals("weather", body.getJSONArray("tools").getJSONObject(0).getJSONObject("function").getString("name"));
        assertEquals(0.7, body.getDouble("temperature"), 0.001);
        assertFalse(body.has("stream"));
        answer(c, r);
        r = ai.chat(c, TOOLS);
        assertEquals("Sunny.", r.getText());
        assertEquals(Reply.StopReason.FINISHED, r.getStopReason());
        checkChatMessages(fake.body(1).getJSONArray("messages"));
        assertFalse(fake.body(1).getJSONArray("messages").getJSONObject(2).has("annotations"));
    }

    @Test
    void openAIChatStopsAndErrors() throws Exception {
        OpenAI ai = new OpenAI("k", "gpt-chat", false, fake().url() + "/v1/chat/completions");
        fake.reply("{'choices':[{'finish_reason':'length','message':{'content':'Par'}}]}")
                .reply("{'choices':[{'finish_reason':'stop','message':{'content':null,'refusal':'No.'}}]}")
                .reply("{'choices':[{'finish_reason':'tool_calls','message':{'tool_calls':["
                        + "{'id':'c1','type':'function','function':{'name':'weather','arguments':'{\\'ci'}}]}}]}")
                .reply(500, "boom");
        assertEquals(Reply.StopReason.LENGTH, ai.chat(question(), TOOLS).getStopReason());
        Reply r = ai.chat(question(), TOOLS);
        assertEquals(Reply.StopReason.REFUSED, r.getStopReason());
        assertEquals("No.", r.getText());
        r = ai.chat(question(), TOOLS);
        assertNotNull(r.getToolCalls().get(0).getArgumentsError());
        checkHttpError(ai, "OpenAI");
    }

    /* ------------------------------ OpenAI responses ------------------------------ */

    private static final String RESPONSES_TOOLS = "{'status':'completed','error':null,'output':["
            + "{'type':'reasoning','id':'rs_1','summary':[],'encrypted_content':'ENC'},"
            + "{'type':'function_call','id':'fc_1','call_id':'c1','name':'weather','arguments':'{\\'city\\':\\'Paris\\'}'},"
            + "{'type':'function_call','id':'fc_2','call_id':'c2','name':'clock','arguments':'{}'}],"
            + "'usage':{'input_tokens':13,'output_tokens':9}}";
    private static final String RESPONSES_DONE = "{'status':'completed','output':[{'type':'message','role':'assistant',"
            + "'content':[{'type':'output_text','text':'Sunny.'}]}],'usage':{'input_tokens':40,'output_tokens':2}}";

    @Test
    void openAIResponsesRoundTrip() throws Exception {
        OpenAI ai = new OpenAI("k", "o-pro", true);
        OpenAI.setResponsesUrl(fake().url() + "/v1/responses");
        fake.reply(RESPONSES_TOOLS).reply(RESPONSES_DONE);
        Conversation c = question();
        Reply r = ai.chat(c, TOOLS);
        checkCalls(r, "c1", "c2");
        checkTokens(r, 13, 9);
        JSONObject body = fake.body(0);
        assertEquals("Be brief.", body.getString("instructions"));
        assertEquals("medium", body.getJSONObject("reasoning").getString("effort"));
        assertFalse(body.getJSONArray("tools").getJSONObject(0).getBoolean("strict"));
        assertEquals("weather", body.getJSONArray("tools").getJSONObject(0).getString("name"));
        answer(c, r);
        assertEquals("Sunny.", ai.chat(c, TOOLS).getText());
        JSONArray input = fake.body(1).getJSONArray("input");
        assertEquals(6, input.length());
        JSONArray output = new JSONObject(RESPONSES_TOOLS.replace('\'', '"')).getJSONArray("output");
        for (int i = 0; i < 3; i++)
            assertEquals(tree(output.getJSONObject(i)), tree(input.getJSONObject(i + 1)));
        same("{'type':'function_call_output','call_id':'c1','output':'sunny'}", input.getJSONObject(4));
        same("{'type':'function_call_output','call_id':'c2','output':'Error: no clock'}", input.getJSONObject(5));
    }

    @Test
    void openAIResponsesStopsAndWebSearch() throws Exception {
        OpenAI ai = new OpenAI("k", "gpt-search", false);
        ai.setWebSearch(true);
        OpenAI.setResponsesUrl(fake().url() + "/v1/responses");
        fake.reply("{'status':'incomplete','incomplete_details':{'reason':'max_output_tokens'},'output':[]}")
                .reply("{'status':'completed','output':[{'type':'message','content':[{'type':'refusal','refusal':'No.'}]}]}")
                .reply("{'status':'failed','error':{'message':'boom'},'output':[]}")
                .reply(500, "boom");
        assertEquals(Reply.StopReason.LENGTH, ai.chat(question(), null).getStopReason());
        assertEquals("web_search", fake.body(0).getJSONArray("tools").getJSONObject(0).getString("type"));
        assertEquals(Reply.StopReason.REFUSED, ai.chat(question(), null).getStopReason());
        assertThrows(Exception.class, () -> ai.chat(question(), null));
        checkHttpError(ai, "OpenAI");
    }

    @Test
    void openAIFallsBackToResponses() throws Exception {
        OpenAI.setResponsesUrl(fake().url() + "/v1/responses");
        OpenAI only = new OpenAI("k", "fallback-404", false, fake.url() + "/v1/chat/completions");
        fake.reply(404, "{'error':{'message':'This is not a chat model'}}").reply(RESPONSES_DONE).reply(RESPONSES_DONE);
        assertEquals("Sunny.", only.chat(question(), TOOLS).getText());
        assertEquals("Sunny.", only.chat(question(), TOOLS).getText());
        assertEquals("/v1/responses", fake.requests.get(2).path);
        assertTrue(OpenAI.isResponsesOnlyModel("fallback-404"));

        OpenAI tools = new OpenAI("k", "fallback-400", false, fake.url() + "/v1/chat/completions");
        fake.reply(400, "{'error':{'message':'Function tools are not supported here. Use /v1/responses instead.'}}")
                .reply(RESPONSES_DONE).reply(RESPONSES_DONE).reply(CHAT_DONE);
        tools.chat(question(), TOOLS);
        tools.chat(question(), TOOLS);
        assertEquals("/v1/responses", fake.requests.get(5).path);
        tools.chat(question(), null);                       // without tools, still chat completions
        assertEquals("/v1/chat/completions", fake.requests.get(6).path);
        assertFalse(OpenAI.isResponsesOnlyModel("fallback-400"));   // send() is not rerouted

        OpenAI pinned = new OpenAI("k", "fallback-pinned", false, fake.url() + "/v1/chat/completions");
        pinned.setApi(OpenAI.Api.CHAT_COMPLETIONS);
        fake.reply(404, "{'error':{'message':'This is not a chat model'}}");
        assertThrows(Exception.class, () -> pinned.chat(question(), TOOLS));
    }

    /* ------------------------------ OpenRouter ------------------------------ */

    @Test
    void openRouterRoundTripAndErrors() throws Exception {
        OpenRouter ai = new OpenRouter("k", "a/b", fake().url() + "/api/v1/chat/completions");
        ai.setReasoningEffort("low");
        fake.reply(CHAT_TOOLS).reply(CHAT_DONE)
                .reply("{'choices':[{'finish_reason':'length','message':{'content':'Par'}}]}")
                .reply("{'error':{'code':502,'message':'boom'}}")
                .reply(404, "{'error':{'message':'No endpoints found that support tool use.'}}")
                .reply(500, "boom");
        Conversation c = question();
        Reply r = ai.chat(c, TOOLS);
        checkCalls(r, "c1", "c2");
        checkTokens(r, 12, 8);
        assertEquals("low", fake.body(0).getJSONObject("reasoning").getString("effort"));
        assertFalse(fake.body(0).has("plugins"));
        answer(c, r);
        assertEquals("Sunny.", ai.chat(c, TOOLS).getText());
        checkChatMessages(fake.body(1).getJSONArray("messages"));
        assertEquals("ENC", fake.body(1).getJSONArray("messages").getJSONObject(2)
                .getJSONArray("reasoning_details").getJSONObject(0).getString("data"));

        assertEquals(Reply.StopReason.LENGTH, ai.chat(question(), TOOLS).getStopReason());
        assertThrows(Exception.class, () -> ai.chat(question(), TOOLS));
        assertThrows(ToolsNotSupportedException.class, () -> ai.chat(question(), TOOLS));
        checkHttpError(ai, "OpenRouter");
    }

    /* ------------------------------ Ollama ------------------------------ */

    private static final String OLLAMA_TOOLS = "{'message':{'role':'assistant','content':'','thinking':'hm','tool_calls':["
            + "{'id':'c1','function':{'name':'weather','arguments':{'city':'Paris'}}},"
            + "{'function':{'name':'clock','arguments':{}}}]},'done':true,'done_reason':'stop','prompt_eval_count':14,'eval_count':6}";

    @Test
    void ollamaRoundTripAndErrors() throws Exception {
        Ollama ai = new Ollama(fake().url(), "m");
        fake.reply(OLLAMA_TOOLS)
                .reply("{'message':{'role':'assistant','content':'Sunny.'},'done_reason':'stop'}")
                .reply("{'message':{'role':'assistant','content':'Par'},'done_reason':'length'}")
                .reply(400, "{'error':'registry.ollama.ai/library/m does not support tools'}")
                .reply(500, "boom");
        Conversation c = question();
        Reply r = ai.chat(c, TOOLS);
        String generated = r.getToolCalls().get(1).getId();
        assertTrue(generated.startsWith("call_"));
        checkCalls(r, "c1", generated);
        checkTokens(r, 14, 6);
        assertEquals("/api/chat", fake.requests.get(0).path);
        assertFalse(fake.body(0).getBoolean("stream"));
        assertEquals(2, fake.body(0).getJSONArray("tools").length());

        assertFalse(fake.body(0).has("options"));

        answer(c, r);
        ai.setContextLength(32768);
        Reply done = ai.chat(c, TOOLS);
        assertEquals(32768, fake.body(1).getJSONObject("options").getInt("num_ctx"));
        assertEquals("Sunny.", done.getText());
        assertNull(done.getInputTokens());
        JSONArray messages = fake.body(1).getJSONArray("messages");
        assertEquals("hm", messages.getJSONObject(2).getString("thinking"));
        same("{'role':'tool','tool_name':'weather','tool_call_id':'c1','content':'sunny'}", messages.getJSONObject(3));
        assertEquals("Error: no clock", messages.getJSONObject(4).getString("content"));

        assertEquals(Reply.StopReason.LENGTH, ai.chat(question(), TOOLS).getStopReason());
        assertThrows(ToolsNotSupportedException.class, () -> ai.chat(question(), TOOLS));
        assertEquals(400, ai.getResponseCode());
        assertTrue(ai.getResponseString().contains("does not support tools"));
        checkHttpError(ai, "Ollama");
    }

    /* ------------------------------ Across providers ------------------------------ */

    @Test
    void anotherProvidersTurnIsRebuiltFromTheNeutralForm() throws Exception {
        Anthropic ai = anthropic();
        fake.reply(ANTHROPIC_TOOLS)
                .reply("{'message':{'role':'assistant','content':'ok'}}");
        Conversation c = question();
        answer(c, ai.chat(c, TOOLS));
        new Ollama(fake.url(), "m").chat(c, TOOLS);
        JSONObject turn = fake.body(1).getJSONArray("messages").getJSONObject(2);
        assertEquals("Looking. ", turn.getString("content"));
        assertFalse(turn.toString().contains("SIG"));
        assertEquals("t1", turn.getJSONArray("tool_calls").getJSONObject(0).getString("id"));
        int size = c.size();
        c.addUser("again");
        c.truncate(size);
        assertEquals(size, c.size());
    }

    /* ------------------------------ Timeout and cancellation ------------------------------ */

    /** A server that reads the request, never answers, and notes when the client hangs up. */
    private static final class Silent implements AutoCloseable {
        final ServerSocket socket = new ServerSocket(0);
        final CompletableFuture<Void> received = new CompletableFuture<>();
        final CompletableFuture<Void> hungUp = new CompletableFuture<>();

        Silent() throws IOException {
            Thread t = new Thread(() -> {
                try (Socket s = socket.accept()) {
                    InputStream in = s.getInputStream();
                    byte[] buffer = new byte[4096];
                    try {
                        while (in.read(buffer) >= 0)
                            received.complete(null);
                    } catch (IOException reset) {
                        // a reset is a hang-up too
                    }
                    hungUp.complete(null);
                } catch (IOException e) {
                    hungUp.completeExceptionally(e);
                }
            });
            t.setDaemon(true);
            t.start();
        }

        String url() {
            return "http://127.0.0.1:" + socket.getLocalPort();
        }

        @Override
        public void close() throws IOException {
            socket.close();
        }
    }

    private static List<ToolChat> clients(String url) {
        return List.of(new Anthropic("k", "m", url), new OpenAI("k", "gpt-4o", false, url),
                new OpenRouter("k", "a/b", url), new Ollama(url, "m"));
    }

    @Test
    void timeout() throws Exception {
        for (int i = 0; i < 4; i++)
            try (Silent s = new Silent()) {
                ToolChat ai = clients(s.url()).get(i);
                assertThrows(HttpTimeoutException.class,
                        () -> ai.chat(question(), TOOLS, Duration.ofMillis(300)));
                s.hungUp.get(5, TimeUnit.SECONDS);
            }
    }

    @Test
    void interruptAbortsTheRequest() throws Exception {
        for (int i = 0; i < 4; i++)
            try (Silent s = new Silent()) {
                ToolChat ai = clients(s.url()).get(i);
                AtomicReference<Throwable> thrown = new AtomicReference<>();
                Thread caller = new Thread(() -> {
                    try {
                        ai.chat(question(), TOOLS);
                    } catch (Throwable e) {
                        thrown.set(e);
                    }
                });
                caller.start();
                s.received.get(5, TimeUnit.SECONDS);
                caller.interrupt();
                caller.join(5000);
                assertInstanceOf(InterruptedException.class, thrown.get());
                s.hungUp.get(5, TimeUnit.SECONDS);
            }
    }

    /* ------------------------------ The existing methods ------------------------------ */

    @Test
    void sendAndOllamaChatAreUnchanged() throws Exception {
        fake();
        fake.reply("data: {'type':'message_stop'}\n\n")
                .reply("data: [DONE]\n\n")
                .reply("data: [DONE]\n\n")
                .reply("{'response':'ok'}")
                .reply("{'message':{'content':'ok'}}");
        new Anthropic("k", "m", fake.url()).send("q");
        new OpenAI("k", "gpt-4o", false, fake.url()).send("q");
        new OpenRouter("k", "a/b", fake.url()).send("q");
        new Ollama(fake.url(), "m").send("q");
        Ollama o = new Ollama(fake.url(), "m");
        assertEquals("ok", o.chat(List.of(Map.of("role", "user", "content", "q"))));
        assertEquals(200, o.getResponseCode());

        same("{'model':'m','max_tokens':4096,'stream':true,'messages':[{'role':'user','content':[{'type':'text','text':'q'}]}]}",
                fake.body(0));
        String chat = "'stream':true,'temperature':0.7,'top_p':0.7,'messages':[{'role':'system','content':'You are a helpful assistant.'},"
                + "{'role':'user','content':[{'type':'text','text':'q'}]}]}";
        same("{'model':'gpt-4o'," + chat, new JSONObject(fake.requests.get(1).text));
        same("{'model':'a/b'," + chat, new JSONObject(fake.requests.get(2).text));
        same("{'model':'m','prompt':'q','stream':false}", fake.body(3));
        same("{'model':'m','messages':[{'role':'user','content':'q'}],'stream':false}", fake.body(4));
    }
}
