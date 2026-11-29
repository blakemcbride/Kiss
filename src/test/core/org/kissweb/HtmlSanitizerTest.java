package org.kissweb;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.*;

/**
 * Tests for {@link HtmlSanitizer}.
 */
class HtmlSanitizerTest {

    private static String c(String s) {
        return HtmlSanitizer.clean(s);
    }

    @Test
    void nullAndEmpty() {
        assertEquals("", c(null));
        assertEquals("", c(""));
        assertEquals("", HtmlSanitizer.text(null));
    }

    @Test
    void formattingTagsKept_caseNormalized() {
        assertEquals("<p><b>bold</b> <em>x</em></p>", c("<P><B>bold</B> <Em>x</Em></P>"));
        assertEquals("a<br>b<hr>", c("a<br/>b<hr />"));
        assertEquals("<table><tr><td colspan=\"2\">x</td></tr></table>", c("<table><tr><td colspan='2' onclick=\"x()\">x</td></tr></table>"));
    }

    @Test
    void attributesStripped() {
        assertEquals("<p>hi</p>", c("<p style=\"x\" onclick=\"alert(1)\" class=a>hi</p>"));
        assertEquals("<td>x</td>", c("<td colspan=\"abc\" rowspan=\"123\">x</td>"));
    }

    @Test
    void safeLinks() {
        assertEquals("<a href=\"http://x.com/a?b=1&amp;c=2\" target=\"_blank\" rel=\"noopener noreferrer\">l</a>",
                c("<a href=\"http://x.com/a?b=1&c=2\">l</a>"));
        assertEquals("<a href=\"mailto:a@b.com\" target=\"_blank\" rel=\"noopener noreferrer\">m</a>", c("<a href='mailto:a@b.com'>m</a>"));
        assertEquals("<a href=\"HTTPS://x.com\" target=\"_blank\" rel=\"noopener noreferrer\">m</a>", c("<a href=HTTPS://x.com>m</a>"));
    }

    @Test
    void hostileLinkSchemes() {
        String[] bad = {
                "javascript:alert(1)", "JaVaScRiPt:alert(1)", "java&#x09;script:alert(1)", "jav\tascript:alert(1)",
                "java\nscript:alert(1)", "\u0001javascript:alert(1)", "java\u0000script:alert(1)", " javascript:alert(1)",
                "&#106;avascript:alert(1)", "data:text/html;base64,AAAA", "vbscript:x", "//evil.com", "/rel", ""
        };
        for (String h : bad) {
            String out = c("<a href=\"" + h.replace("\"", "&quot;") + "\">x</a>");
            assertEquals("<a>x</a>", out, "href " + h);
        }
    }

    @Test
    void quotesInHrefEscaped() {
        String out = c("<a href='http://x.com/\"onmouseover=\"alert(1)'>x</a>");
        assertFalse(out.contains("\"onmouseover"), out);
        assertTrue(out.contains("&quot;"), out);
    }

    @Test
    void droppedElementsWithContent() {
        assertEquals("ab", c("a<script>alert(1)</script>b"));
        assertEquals("ab", c("a<style>p{}</style>b"));
        assertEquals("ab", c("a<IFRAME src=x>zz</iframe>b"));
        assertEquals("ab", c("a<svg><script>alert(1)</script></svg>b"));
        assertEquals("ab", c("a<math><mi>x</mi></math>b"));
        assertEquals("ab", c("a<form action=x><input name=n></form>b"));
        assertEquals("a", c("a<script>alert(1)"));       // unterminated: rest dropped
        assertEquals("ab", c("a<object data=x></object>b"));
    }

    @Test
    void nestedDroppedElements_neverProduceMarkup() {
        String out = c("<script><script></script><img src=x onerror=alert(1)></script>t");
        assertFalse(out.contains("<img"), out);
        assertFalse(out.contains("<script"), out);
        out = c("<svg><svg></svg><a href=\"javascript:x\">k</a></svg>");
        assertFalse(out.contains("javascript"), out);
    }

    @Test
    void commentsAndDirectives() {
        assertEquals("ab", c("a<!-- <script>x</script> -->b"));
        assertEquals("a", c("a<!-- unterminated"));
        assertEquals("ab", c("a<!DOCTYPE html>b"));
        assertEquals("ab", c("a<?xml version=1?>b"));
    }

    @Test
    void unterminatedAndStrayBrackets() {
        assertEquals("a &lt; b", c("a < b"));
        assertEquals("a &gt; b", c("a > b"));
        assertEquals("&lt;a href=\"x", c("<a href=\"x"));
        assertEquals("<p>x", c("<p<b>x"));
        assertEquals("1 &lt;&gt; 2", c("1 <> 2"));
    }

    @Test
    void unknownTagsDroppedTextKept() {
        assertEquals("hi", c("<img src=x onerror=alert(1)>hi"));
        assertEquals("hi", c("<custom-tag>hi</custom-tag>"));
        assertEquals("hi", c("<scr\u0000ipt>hi</scr\u0000ipt>"));
    }

    @Test
    void gtInsideAttributeCannotSmuggleMarkup() {
        String out = c("<a title=\">\" href=\"http://x.com\" onclick=\"alert(1)\">x</a>");
        assertEquals("<a>\" href=\"http://x.com\" onclick=\"alert(1)\"&gt;x</a>", out);   // the rest is inert text, no markup
        out = c("<p title=\"><img src=x onerror=alert(1)>\">x</p>");
        assertFalse(out.contains("<img"), out);
        assertEquals(-1, out.indexOf("<img"));
    }

    @Test
    void onlyAllowListedTagsEverEmitted() {
        String[] inputs = {
                "<p/onclick=alert(1)>x", "<a/href=javascript:alert(1)>x</a>", "<b\u0000 onclick=x>x</b>", "<<script>script>alert(1)<</script>/script>",
                "<scr<script>ipt>alert(1)</scr</script>ipt>", "<a href=\"x\" href=\"javascript:y\">z</a>",
                "<a title=' href=javascript:alert(1)'>z</a>", "<p>&lt;script&gt;alert(1)&lt;/script&gt;</p>"
        };
        for (String in : inputs) {
            String out = c(in);
            assertFalse(out.toLowerCase().contains("javascript:"), out);
            assertFalse(out.contains("onclick"), out);
            // strip allowed tags; nothing with '<' may remain
            String rest = out.replaceAll("</?(a|b|p)( href=\"[^\"]*\" target=\"_blank\" rel=\"noopener noreferrer\")?>", "");
            assertFalse(rest.contains("<"), out);
        }
    }

    @Test
    void entitiesPassThrough() {
        assertEquals("<p>a &amp; b &lt;c&gt; &nbsp;</p>", c("<p>a &amp; b &lt;c&gt; &nbsp;</p>"));
    }

    @Test
    void text_stripsTagsAndDecodes() {
        assertEquals("Hello\nworld & <x>", HtmlSanitizer.text("<p>Hello</p><p>world &amp; &lt;x&gt;</p><script>bad()</script>"));
    }

    @Test
    void manyUnterminatedBrackets_isFast() {
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < 300_000; i++)
            sb.append('<');
        long t = System.nanoTime();
        String out = c(sb.toString());
        assertEquals(300_000 * 4, out.length());
        assertTrue((System.nanoTime() - t) / 1_000_000 < 2000, "quadratic scan");
    }
}
