package org.kissweb;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

import java.util.ArrayList;
import java.util.List;

/**
 * Things to close when the current request ends.  A request is one web service call or one cron
 * job.  Code that opens something for the length of a request registers it with
 * {@link #add(AutoCloseable)}, and Kiss closes it where the request ends, whether it ended
 * normally or with an error, so the application code needs no <code>try</code> or
 * <code>close</code> of its own.
 * <br><br>
 * The list is kept for the current thread and is removed when the request ends, so nothing is
 * left behind on a thread that a pool hands to another request.  With nothing registered, which
 * is the normal case, ending a request costs one null check.
 *
 * @author Blake McBride
 */
public final class RequestCleanup {

    private static final Logger logger = LogManager.getLogger(RequestCleanup.class);

    private static final ThreadLocal<List<AutoCloseable>> pending = new ThreadLocal<>();

    private RequestCleanup() {
    }

    /**
     * Registers something to be closed when the current request ends.  Registering the same
     * object twice has no effect.
     *
     * @param resource what to close
     */
    public static void add(AutoCloseable resource) {
        if (resource == null)
            return;
        List<AutoCloseable> list = pending.get();
        if (list == null) {
            list = new ArrayList<>();
            pending.set(list);
        }
        for (AutoCloseable each : list)
            if (each == resource)
                return;
        list.add(resource);
    }

    /**
     * Takes back something registered with {@link #add(AutoCloseable)}, for code that has closed
     * it already.
     *
     * @param resource what is no longer to be closed
     */
    public static void remove(AutoCloseable resource) {
        final List<AutoCloseable> list = pending.get();
        if (list == null)
            return;
        list.removeIf(each -> each == resource);
        if (list.isEmpty())
            pending.remove();
    }

    /**
     * Closes everything registered on the current thread, the most recent first, and forgets it.
     * An error in one close is logged and the others are still closed.  Kiss calls this where a
     * request ends.
     */
    public static void run() {
        final List<AutoCloseable> list = pending.get();
        if (list == null)
            return;
        pending.remove();
        run(list);
    }

    /**
     * Takes the current thread's list away without closing anything, for a request that ends
     * later, possibly on another thread.  The list is closed with {@link #run(List)}.
     *
     * @return the list, or null if nothing is registered
     */
    public static List<AutoCloseable> detach() {
        final List<AutoCloseable> list = pending.get();
        if (list != null)
            pending.remove();
        return list;
    }

    /**
     * Closes everything in a list obtained from {@link #detach()}, the most recent first.
     *
     * @param list the list; may be null
     */
    public static void run(List<AutoCloseable> list) {
        if (list == null)
            return;
        for (int i = list.size() - 1; i >= 0; i--)
            try {
                list.get(i).close();
            } catch (Throwable e) {
                logger.error("Error closing a request's resource", e);
            }
        list.clear();
    }
}
