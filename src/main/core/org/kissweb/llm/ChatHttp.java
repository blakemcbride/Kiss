package org.kissweb.llm;

import org.kissweb.json.JSONObject;

import java.io.IOException;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.net.http.HttpTimeoutException;
import java.time.Duration;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;

/**
 * The HTTP call behind {@link ToolChat#chat}: one POST bounded by a deadline and aborted when the
 * calling thread is interrupted.  It is not retried.
 */
final class ChatHttp {

    private static final class Holder {
        static final HttpClient CLIENT = HttpClient.newBuilder()
                .connectTimeout(Duration.ofSeconds(60))
                .build();
    }

    private ChatHttp() {
    }

    /** The {@code System.nanoTime()} value at which a call starting now must be over. */
    static long deadline(Duration timeout, Duration dflt) {
        return System.nanoTime() + (timeout != null ? timeout : dflt).toNanos();
    }

    static HttpResponse<String> post(HttpRequest.Builder request, JSONObject body, long deadline)
            throws IOException, InterruptedException {
        if (Thread.interrupted())
            throw new InterruptedException();
        long remaining = deadline - System.nanoTime();
        if (remaining <= 0)
            throw new HttpTimeoutException("request timed out");
        CompletableFuture<HttpResponse<String>> future = Holder.CLIENT.sendAsync(
                request.header("Content-Type", "application/json")
                        .POST(HttpRequest.BodyPublishers.ofString(body.toString()))
                        .build(),
                HttpResponse.BodyHandlers.ofString());
        try {
            return future.get(remaining, TimeUnit.NANOSECONDS);
        } catch (InterruptedException e) {
            future.cancel(true);
            throw e;
        } catch (TimeoutException e) {
            future.cancel(true);
            throw new HttpTimeoutException("request timed out");
        } catch (ExecutionException e) {
            if (e.getCause() instanceof IOException io)
                throw io;
            throw new IOException("HTTP request failed: " + e.getCause(), e.getCause());
        }
    }

    /** The exception for a failed call, told apart when the model cannot use the offered tools. */
    static Exception failure(String provider, int status, String body, List<Tool> tools) {
        String message = provider + " request failed with HTTP " + status + ": " + body;
        if (tools != null && !tools.isEmpty() && body != null) {
            String lower = body.toLowerCase();
            if (lower.contains("does not support tools") || lower.contains("support tool use"))
                return new ToolsNotSupportedException(message);
        }
        return new Exception(message);
    }
}
