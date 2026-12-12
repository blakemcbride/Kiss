package org.kissweb.rules;

import java.io.Writer;
import java.lang.reflect.Constructor;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;

/**
 * The only class that knows Morendo.  Everything is reached by reflection, so Kiss compiles,
 * loads and runs without the Morendo jar; only a program that asks for rules needs it.
 * <br><br>
 * The classes and methods are looked up once, the first time rules are asked for.
 */
final class MorendoEngine {

    private static final String RULE_BASE = "org.morendo.rete.RuleBase";
    private static final String RETE = "org.morendo.rete.Rete";
    private static final String FACT = "org.morendo.rete.Fact";

    /** Null when Morendo can be used; otherwise why it cannot. */
    private static String unavailable;
    private static boolean looked;

    private static Constructor<?> newRuleBase;
    private static Method baseLoad, baseEval, baseDerive, baseCopy, baseNewEngine;
    private static Method assertFact, modifyFact, retractFact, currentFact, getFactValues, getSlotNames;
    private static Method resetAll, fire, fireMax, close, getDeffactCount, addPrintWriter;

    private MorendoEngine() {
    }

    /** Looks Morendo up, once. */
    private static synchronized void look() {
        if (looked)
            return;
        looked = true;
        try {
            final Class<?> base = find(RULE_BASE);
            final Class<?> rete = find(RETE);
            final Class<?> fact = find(FACT);
            newRuleBase = base.getConstructor();
            baseLoad = base.getMethod("load", String.class);
            baseEval = base.getMethod("eval", String.class);
            baseDerive = base.getMethod("deriveTemplates", String[].class);
            baseCopy = base.getMethod("copy");
            baseNewEngine = base.getMethod("newEngine");
            assertFact = rete.getMethod("assertFact", String.class, Map.class);
            modifyFact = rete.getMethod("modifyFact", fact, Map.class);
            retractFact = rete.getMethod("retractFact", fact);
            currentFact = rete.getMethod("currentFact", fact);
            getFactValues = rete.getMethod("getFactValues", String.class);
            getSlotNames = rete.getMethod("getSlotNames", String.class);
            resetAll = rete.getMethod("resetAll");
            fire = rete.getMethod("fire");
            fireMax = rete.getMethod("fire", int.class);
            close = rete.getMethod("close");
            getDeffactCount = rete.getMethod("getDeffactCount");
            addPrintWriter = rete.getMethod("addPrintWriter", String.class, Writer.class);
        } catch (ClassNotFoundException | NoClassDefFoundError e) {
            unavailable = "Rules need the Morendo jar (morendo-core) in the application's libs directory; "
                    + e.getMessage() + " was not found.";
        } catch (UnsupportedClassVersionError e) {
            unavailable = "Rules need Java 21 or later; this is Java " + System.getProperty("java.version") + ".";
        } catch (NoSuchMethodException e) {
            unavailable = "The Morendo jar is too old for Kiss rules (it lacks " + e.getMessage()
                    + "); use Morendo 3.4.0 or later.";
        } catch (LinkageError e) {
            unavailable = "The Morendo jar could not be loaded: " + e;
        }
    }

    private static Class<?> find(String name) throws ClassNotFoundException {
        try {
            return Class.forName(name, true, MorendoEngine.class.getClassLoader());
        } catch (ClassNotFoundException e) {
            final ClassLoader context = Thread.currentThread().getContextClassLoader();
            if (context == null)
                throw e;
            return Class.forName(name, true, context);
        }
    }

    /** Whether Morendo can be used. */
    static boolean isAvailable() {
        look();
        return unavailable == null;
    }

    /** Throws, saying why, when Morendo cannot be used. */
    static void require() {
        look();
        if (unavailable != null)
            throw new RuleException(unavailable);
    }

    // ---- rule bases

    /** A new, empty rule base that works its templates out from its rules. */
    static Object newRuleBase(String... extraSlots) {
        require();
        try {
            final Object base = newRuleBase.newInstance();
            call(baseDerive, base, (Object) extraSlots);
            return base;
        } catch (InstantiationException | IllegalAccessException e) {
            throw new RuleException("Cannot create a Morendo rule base", e);
        } catch (InvocationTargetException e) {
            throw unwrap(e);
        }
    }

    /** Reads a rule file into the base. */
    static void load(Object base, String file) {
        call(baseLoad, base, file);
    }

    /** Adds rule text to the base. */
    static void eval(Object base, String text) {
        call(baseEval, base, text);
    }

    /** A base that starts as the given one and is extended on its own. */
    static Object copy(Object base) {
        return call(baseCopy, base);
    }

    /** A new engine holding the base's rules, with nothing asserted by a reset yet. */
    static Object newEngine(Object base) {
        return call(baseNewEngine, base);
    }

    // ---- engines

    static Object assertFact(Object engine, String template, Map<String, Object> values) {
        return call(assertFact, engine, template, values);
    }

    static Object modifyFact(Object engine, Object fact, Map<String, Object> values) {
        return call(modifyFact, engine, fact, values);
    }

    /** Retracts the fact, or the one a rule's modify put in its place; nothing if it is gone. */
    static void retractFact(Object engine, Object fact) {
        final Object live = call(currentFact, engine, fact);
        if (live != null)
            call(retractFact, engine, live);
    }

    @SuppressWarnings("unchecked")
    static List<Map<String, Object>> getFactValues(Object engine, String template) {
        return (List<Map<String, Object>>) call(getFactValues, engine, template);
    }

    @SuppressWarnings("unchecked")
    static List<String> getSlotNames(Object engine, String template) {
        return (List<String>) call(getSlotNames, engine, template);
    }

    /** Retracts every fact and asserts the facts of the deffacts again. */
    static void reset(Object engine) {
        call(resetAll, engine);
    }

    static int fire(Object engine) {
        return (Integer) call(fire, engine);
    }

    static int fire(Object engine, int max) {
        return (Integer) call(fireMax, engine, max);
    }

    static void close(Object engine) {
        call(close, engine);
    }

    /** The number of facts in the engine, the initial fact included. */
    static int factCount(Object engine) {
        return (Integer) call(getDeffactCount, engine);
    }

    /** Sends what the rules print to a writer. */
    static void addPrintWriter(Object engine, String name, Writer writer) {
        call(addPrintWriter, engine, name, writer);
    }

    private static Object call(Method method, Object target, Object... args) {
        try {
            return method.invoke(target, args);
        } catch (IllegalAccessException e) {
            throw new RuleException("Cannot call Morendo's " + method.getName(), e);
        } catch (InvocationTargetException e) {
            throw unwrap(e);
        }
    }

    /** Morendo's own error, with its message, as a RuleException. */
    private static RuleException unwrap(InvocationTargetException e) {
        final Throwable cause = e.getCause() == null ? e : e.getCause();
        if (cause instanceof RuleException)
            return (RuleException) cause;
        String message = cause.getMessage();
        if (message == null || message.isEmpty())
            message = cause.toString();
        return new RuleException(message, cause);
    }
}
