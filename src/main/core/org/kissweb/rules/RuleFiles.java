package org.kissweb.rules;

import org.kissweb.restServer.MainServlet;

import java.io.File;
import java.util.List;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Keeps the rule bases, shared by all threads: the ones loaded at start-up under a label, and
 * those made of a base plus one session's own rules.
 */
final class RuleFiles {

    /** The slot Kiss adds to every template it does not find written out; it keeps equal rows apart. */
    static final String ROW = "_row";

    /** One source of a session's own rules: a file or text. */
    static final class Source {
        final String file;      // resolved path, or null
        final String text;      // rule text, or null

        Source(String file, String text) {
            this.file = file;
            this.text = text;
        }
    }

    /** A base extended with a session's own rules, and what it was built from. */
    private static final class Extended {
        final Object base;          // the Morendo rule base it extends
        final long[] modified;      // the files' modification times
        final Object ruleBase;      // the result

        Extended(Object base, long[] modified, Object ruleBase) {
            this.base = base;
            this.modified = modified;
            this.ruleBase = ruleBase;
        }
    }

    private static final ConcurrentHashMap<String, Object> bases = new ConcurrentHashMap<>();
    private static final ConcurrentHashMap<String, Extended> extended = new ConcurrentHashMap<>();

    private RuleFiles() {
    }

    /**
     * Resolves a file name as <code>IniFile</code> does: an absolute path as it is, a relative
     * one against the back-end directory.
     */
    static String resolve(String file) {
        if (file == null || file.isEmpty())
            throw new RuleException("No rule file name was given.");
        if (new File(file).isAbsolute())
            return file;
        final String base = MainServlet.getApplicationPath();
        return (base == null ? "" : base) + file;
    }

    private static void requireReadable(String path) {
        if (!new File(path).isFile())
            throw new RuleException("Rule file " + path + " does not exist.");
    }

    /** Reads the files into a rule base kept under the label, and checks it by building an engine. */
    static void load(String label, String... files) {
        MorendoEngine.require();
        if (label == null || label.isEmpty())
            throw new RuleException("A rule base needs a label.");
        if (files == null || files.length == 0)
            throw new RuleException("Rule base " + label + " needs at least one rule file.");
        final Object base = MorendoEngine.newRuleBase(ROW);
        for (String file : files) {
            final String path = resolve(file);
            requireReadable(path);
            MorendoEngine.load(base, path);
        }
        MorendoEngine.close(newEngine(base));       // an error in a file is reported here
        bases.put(label, base);
    }

    /** The rule base loaded under a label. */
    static Object base(String label) {
        final Object base = label == null ? null : bases.get(label);
        if (base == null)
            throw new RuleException("No rule base named " + label
                    + " was loaded.  Load it with RuleSession.load in KissInit.groovy.");
        return base;
    }

    /**
     * The base followed by a session's own rules.  It is built once for the same base, sources
     * and file modification times, so a changed file takes effect at the next session.
     */
    static Object extended(String label, Object base, List<Source> sources) {
        final StringBuilder key = new StringBuilder(label);
        final long[] modified = new long[sources.size()];
        for (int i = 0; i < modified.length; i++) {
            final Source source = sources.get(i);
            if (source.file != null) {
                requireReadable(source.file);
                modified[i] = new File(source.file).lastModified();
                key.append("\u0000f").append(source.file);
            } else
                key.append("\u0000t").append(source.text);
        }
        final String k = key.toString();
        final Extended had = extended.get(k);
        if (had != null && had.base == base && java.util.Arrays.equals(had.modified, modified))
            return had.ruleBase;
        final Object ruleBase = MorendoEngine.copy(base);
        for (Source source : sources)
            if (source.file != null)
                MorendoEngine.load(ruleBase, source.file);
            else
                MorendoEngine.eval(ruleBase, source.text);
        extended.put(k, new Extended(base, modified, ruleBase));
        return ruleBase;
    }

    /**
     * A new engine from a rule base, holding its base facts.  Facts must be written in deffacts:
     * one asserted by the file itself would be lost at the first reset, so it is an error.
     */
    static Object newEngine(Object ruleBase) {
        final Object engine = MorendoEngine.newEngine(ruleBase);
        try {
            if (MorendoEngine.factCount(engine) > 1)
                throw new RuleException("A rule file asserts facts outside deffacts.  "
                        + "Write base facts in (deffacts ...) so that every session starts with them.");
            MorendoEngine.reset(engine);
            return engine;
        } catch (RuntimeException e) {
            MorendoEngine.close(engine);
            throw e;
        }
    }

    /** Forgets every rule base; for tests. */
    static void clear() {
        bases.clear();
        extended.clear();
    }
}
