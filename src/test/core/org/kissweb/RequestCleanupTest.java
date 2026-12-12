package org.kissweb;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.*;

/**
 * Tests for {@link RequestCleanup}: what a request registers is closed once when the request
 * ends, and nothing stays behind on the thread.
 */
class RequestCleanupTest {

    private final List<String> closed = new ArrayList<>();

    private AutoCloseable named(String name) {
        return () -> closed.add(name);
    }

    @AfterEach
    void tearDown() {
        RequestCleanup.run();
    }

    @Test
    void whatWasRegisteredIsClosedOnceMostRecentFirst() {
        AutoCloseable a = named("a");
        RequestCleanup.add(a);
        RequestCleanup.add(named("b"));
        RequestCleanup.add(a);                 // the same object again: once
        RequestCleanup.add(null);
        RequestCleanup.run();
        assertEquals(List.of("b", "a"), closed);
        RequestCleanup.run();                  // nothing left
        assertEquals(List.of("b", "a"), closed);
    }

    @Test
    void withNothingRegisteredEndingARequestDoesNothing() {
        RequestCleanup.run();
        assertNull(RequestCleanup.detach());
        RequestCleanup.run(null);
        assertEquals(List.of(), closed);
    }

    @Test
    void whatWasRemovedIsNotClosed() {
        AutoCloseable a = named("a");
        RequestCleanup.add(a);
        RequestCleanup.add(named("b"));
        RequestCleanup.remove(a);
        RequestCleanup.remove(named("never added"));
        RequestCleanup.run();
        assertEquals(List.of("b"), closed);
    }

    @Test
    void anErrorInOneCloseDoesNotStopTheOthers() {
        RequestCleanup.add(named("a"));
        RequestCleanup.add(() -> { throw new IllegalStateException("cannot close"); });
        RequestCleanup.add(named("c"));
        RequestCleanup.run();
        assertEquals(List.of("c", "a"), closed);
    }

    @Test
    void aSecondRequestOnTheSameThreadSeesNothingOfTheFirst() {
        RequestCleanup.add(named("first"));
        RequestCleanup.run();
        closed.clear();
        RequestCleanup.add(named("second"));
        RequestCleanup.run();
        assertEquals(List.of("second"), closed);
    }

    @Test
    void eachThreadHasItsOwnList() throws Exception {
        RequestCleanup.add(named("main"));
        Thread other = new Thread(() -> {
            RequestCleanup.add(named("other"));
            RequestCleanup.run();
        });
        other.start();
        other.join(5000);
        assertEquals(List.of("other"), closed);
        RequestCleanup.run();
        assertEquals(List.of("other", "main"), closed);
    }

    @Test
    void aDetachedListIsClosedLaterFromAnyThread() throws Exception {
        RequestCleanup.add(named("a"));
        RequestCleanup.add(named("b"));
        List<AutoCloseable> list = RequestCleanup.detach();
        RequestCleanup.run();                  // the thread holds nothing any more
        assertEquals(List.of(), closed);
        Thread other = new Thread(() -> RequestCleanup.run(list));
        other.start();
        other.join(5000);
        assertEquals(List.of("b", "a"), closed);
    }
}
