package org.kissweb;

import java.util.Arrays;
import java.util.HashSet;
import java.util.Locale;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Allow-list HTML cleaner for rich text that comes from a user or administrator and is later shown to other users, for example
 * instructions or messages entered through a rich-text editor.
 * <br><br>
 * The result of {@link #clean(String)} is safe to assign to {@code innerHTML}: only the formatting tags below survive, and they never
 * keep an attribute except {@code href} on a link (http, https or mailto only, forced to open in a new tab with
 * {@code rel="noopener noreferrer"}) and {@code colspan}/{@code rowspan} (one or two digits) on table cells.  Every other tag is removed
 * and its text kept; {@code script}, {@code style}, {@code iframe}, {@code object}, {@code embed}, {@code form}, {@code textarea},
 * {@code select}, {@code button}, {@code noscript}, {@code template}, {@code svg} and {@code math} are removed together with their
 * content; comments, doctype and processing instructions are removed; a stray {@code <} or {@code >} is escaped.  Text and entities are
 * otherwise passed through unchanged.
 * <br><br>
 * Allowed tags: a, b, strong, i, em, u, p, br, ul, ol, li, h1-h4, span, div, blockquote, hr, small, sub, sup, table, thead, tbody, tr,
 * th, td.
 * <br><br>
 * Because the output is rebuilt from the allow-list (tag names are written by this class, never copied), nothing in the input can
 * introduce a tag or attribute that is not on the list.
 */
public final class HtmlSanitizer {

    private static final Set<String> ALLOWED = new HashSet<>(Arrays.asList(
            "a", "b", "strong", "i", "em", "u", "p", "br", "ul", "ol", "li", "h1", "h2", "h3", "h4", "span", "div", "blockquote", "hr",
            "small", "sub", "sup", "table", "thead", "tbody", "tr", "th", "td"));
    private static final Set<String> DROP_WITH_CONTENT = new HashSet<>(Arrays.asList(
            "script", "style", "iframe", "object", "embed", "form", "textarea", "select", "button", "noscript", "template", "svg", "math"));
    private static final Set<String> VOID = new HashSet<>(Arrays.asList("br", "hr"));

    private HtmlSanitizer() {
    }

    /**
     * Clean HTML so it can be safely displayed.
     *
     * @param html the untrusted HTML, may be null
     * @return the cleaned HTML, safe for {@code innerHTML}; {@code ""} for null or empty input
     */
    public static String clean(String html) {
        if (html == null || html.isEmpty())
            return "";
        StringBuilder out = new StringBuilder(html.length());
        int n = html.length();
        int i = 0;
        final int lastGt = html.lastIndexOf('>');   // no '>' after this point: every remaining '<' is text (avoids a rescan per '<')
        String skipUntilClose = null;       // inside a dropped element: ignore everything up to its closing tag
        while (i < n) {
            char c = html.charAt(i);
            if (c != '<') {
                if (skipUntilClose == null) {
                    if (c == '>')
                        out.append("&gt;");
                    else
                        out.append(c);
                }
                i++;
                continue;
            }
            if (html.startsWith("<!--", i)) {
                int e = html.indexOf("-->", i + 4);
                i = e < 0 ? n : e + 3;
                continue;
            }
            int end = i < lastGt ? html.indexOf('>', i + 1) : -1;
            if (end < 0) {
                if (skipUntilClose == null)
                    out.append("&lt;");
                i++;
                continue;
            }
            String inner = html.substring(i + 1, end);
            i = end + 1;
            if (inner.startsWith("!") || inner.startsWith("?"))
                continue;
            boolean closing = inner.startsWith("/");
            String body = closing ? inner.substring(1) : inner;
            int k = 0;
            while (k < body.length() && (Character.isLetterOrDigit(body.charAt(k))))
                k++;
            if (k == 0) {                       // not a tag ("a < b"): show it as text
                if (skipUntilClose == null)
                    out.append("&lt;").append(escapeGt(inner)).append("&gt;");
                continue;
            }
            String name = body.substring(0, k).toLowerCase(Locale.ROOT);
            String attrs = body.substring(k);
            if (skipUntilClose != null) {
                if (closing && name.equals(skipUntilClose))
                    skipUntilClose = null;
                continue;
            }
            if (DROP_WITH_CONTENT.contains(name)) {
                if (!closing && !attrs.trim().endsWith("/"))
                    skipUntilClose = name;
                continue;
            }
            if (!ALLOWED.contains(name))
                continue;
            if (closing) {
                if (!VOID.contains(name))
                    out.append("</").append(name).append('>');
                continue;
            }
            out.append('<').append(name);
            if (name.equals("a")) {
                String href = attr(attrs, "href");
                if (href != null && safeUrl(href))
                    out.append(" href=\"").append(escapeAttr(href)).append("\" target=\"_blank\" rel=\"noopener noreferrer\"");
            } else if (name.equals("td") || name.equals("th")) {
                for (String a : new String[]{"colspan", "rowspan"}) {
                    String v = attr(attrs, a);
                    if (v != null && v.matches("\\d{1,2}"))
                        out.append(' ').append(a).append("=\"").append(v).append('"');
                }
            }
            out.append('>');
        }
        return out.toString();
    }

    /**
     * The visible text of the (cleaned) HTML: tags removed, block ends turned into line breaks, entities for the common characters
     * decoded.  The result is plain text, not HTML: do not assign it to {@code innerHTML}.
     *
     * @param html the untrusted HTML, may be null
     * @return plain text; {@code ""} for null or empty input
     */
    public static String text(String html) {
        String s = clean(html);
        s = s.replaceAll("(?i)<br\\s*/?>|</p>|</li>|</div>|</tr>|</h[1-4]>", "\n").replaceAll("<[^>]*>", "");
        s = s.replace("&nbsp;", " ").replace("&lt;", "<").replace("&gt;", ">").replace("&quot;", "\"").replace("&#39;", "'").replace("&amp;", "&");
        return s.replaceAll("[ \\t]+\n", "\n").replaceAll("\n{3,}", "\n\n").trim();
    }

    private static String attr(String attrs, String name) {
        Matcher m = Pattern.compile("(?i)(?:^|\\s)" + name + "\\s*=\\s*(?:\"([^\"]*)\"|'([^']*)'|([^\\s\"'>]+))").matcher(attrs);
        if (!m.find())
            return null;
        return m.group(1) != null ? m.group(1) : m.group(2) != null ? m.group(2) : m.group(3);
    }

    private static boolean safeUrl(String url) {
        String u = url.trim().replaceAll("[\\s\\u0000-\\u001f]", "").toLowerCase(Locale.ROOT);
        return u.startsWith("http://") || u.startsWith("https://") || u.startsWith("mailto:");
    }

    private static String escapeAttr(String v) {
        return v.replace("&", "&amp;").replace("\"", "&quot;").replace("<", "&lt;").replace(">", "&gt;");
    }

    private static String escapeGt(String v) {
        return v.replace("<", "&lt;").replace(">", "&gt;");
    }
}
