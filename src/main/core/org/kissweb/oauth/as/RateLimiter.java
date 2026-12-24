package org.kissweb.oauth.as;

import java.net.InetAddress;
import java.net.UnknownHostException;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HexFormat;
import java.util.Map;

/**
 * Small in-memory fixed-window rate limiter.  The number of keys tracked
 * is bounded; when full of live keys, new keys are refused.
 */
final class RateLimiter {

    private final long windowMillis;
    private final int  maxKeys;
    private final Map<String, long[]> counts = new HashMap<>();   // key -> {window start, count}

    RateLimiter(int windowSeconds, int maxKeys) {
        this.windowMillis = windowSeconds * 1000L;
        this.maxKeys      = maxKeys;
    }

    /**
     * Count one use.
     *
     * @param key   what is being limited, such as a client address
     * @param limit uses allowed per window; 0 or less means unlimited
     * @return true if this use is within the limit
     */
    synchronized boolean allow(String key, int limit) {
        if (limit <= 0)
            return true;
        final long now = System.currentTimeMillis();
        long[] c = counts.get(key);
        if (c == null || now - c[0] >= windowMillis) {
            if (c == null && counts.size() >= maxKeys) {
                counts.values().removeIf(v -> now - v[0] >= windowMillis);
                if (counts.size() >= maxKeys)
                    return false;
            }
            c = new long[]{now, 0};
            counts.put(key, c);
        }
        if (c[1] >= limit)
            return false;
        c[1]++;
        return true;
    }

    /**
     * The key under which a connection address is limited: an IPv6 address
     * counts with the rest of its /64, which one caller usually holds.
     */
    static String addressKey(String address) {
        if (address == null)
            return "";
        if (address.indexOf(':') < 0)
            return address;
        try {
            // A string with a colon is parsed as a literal; no name lookup.
            final byte[] b = InetAddress.getByName(address).getAddress();
            return b.length == 16 ? HexFormat.of().formatHex(Arrays.copyOf(b, 8)) + "/64" : address;
        } catch (UnknownHostException e) {
            return address;
        }
    }

    synchronized void clear() {
        counts.clear();
    }
}
