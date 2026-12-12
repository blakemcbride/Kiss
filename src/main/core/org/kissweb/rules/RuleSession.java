package org.kissweb.rules;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.kissweb.RequestCleanup;
import org.kissweb.database.Connection;
import org.kissweb.database.ConnectionListener;
import org.kissweb.database.Record;

import java.io.Writer;
import java.time.Instant;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.OffsetDateTime;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * A rule session: the rules and facts one request works with, run by the Morendo rule engine.
 * <br><br>
 * Rules are optional in Kiss.  They need the Morendo jar (<code>morendo-core</code>) in the
 * application's <code>libs</code> directory and Java 21 or later.  An application that does not
 * use this class needs neither, and runs exactly as it does without them.
 * <br><br>
 * <b>The base.</b>  The rules and facts common to every request are written in one or more rule
 * files and loaded once, at start-up, under a label of the application's choosing.  This is done
 * in <code>KissInit.groovy</code>:
 * <pre>
 *     RuleSession.load("sales-rules", "rules/common.clp", "rules/sales.clp")
 * </pre>
 * A change to a base file takes effect when the server is restarted.  The files need no
 * <code>deftemplate</code>: the slots of each kind of fact are worked out from the rules.
 * <br><br>
 * <b>A session.</b>  A service opens a session on a base.  The session is private to the request
 * and starts with the base's rules and facts:
 * <pre>
 *     RuleSession rules = RuleSession.open(db, "sales-rules")
 *     rules.add(db.fetchAll("select * from orders where customer_id = ?", id))
 *     for (Map h : rules.getFacts("hold"))
 *         ...
 * </pre>
 * The rows a service adds become facts, named after their table unless a name is given, with the
 * columns as slots.  {@link #getFacts(String)} runs the rules and returns their conclusions.
 * Rules do not write to the database; the service does.
 * <br><br>
 * A record that was added and is then updated or deleted changes or removes its fact, and a
 * rollback of the connection puts the session back to the base facts.
 * <br><br>
 * A session is not closed by the service.  Kiss closes it when the service or cron job ends.
 * <br><br>
 * A session belongs to one request and is used by one thread at a time.
 *
 * @author Blake McBride
 */
public final class RuleSession implements AutoCloseable {

    private static final Logger logger = LogManager.getLogger(RuleSession.class);

    /** A record that became a fact. */
    private static final class Tracked {
        final String name;
        Object fact;

        Tracked(String name, Object fact) {
            this.name = name;
            this.fact = fact;
        }
    }

    private final String label;
    private final Connection db;
    private final Object base;
    private final List<RuleFiles.Source> own = new ArrayList<>();
    private final Map<Record, Tracked> tracked = new IdentityHashMap<>();
    private final Map<String, List<String>> slotCache = new HashMap<>();
    private final Set<String> warned = new HashSet<>();
    private final ConnectionListener listener;
    private Object engine;
    private long row;
    private boolean needsReset;
    private boolean closed;

    private RuleSession(Connection db, String label) {
        MorendoEngine.require();        // says what is missing when rules cannot be used
        this.db = db;
        this.label = label;
        this.base = RuleFiles.base(label);
        this.listener = db == null ? null : new ConnectionListener() {
            @Override
            public void recordUpdated(Record rec, List<String> changedColumns) {
                updated(rec, changedColumns);
            }

            @Override
            public void recordDeleted(Record rec) {
                deleted(rec);
            }

            @Override
            public void rolledBack(Connection conn) {
                rolledBackNow();
            }
        };
    }

    // ---- start-up

    /**
     * Tells whether rules can be used: the Morendo jar is present, is recent enough, and Java is
     * 21 or later.  An application that loads rules does not need to ask; {@link #load} reports
     * what is missing.
     *
     * @return true if rules can be used
     */
    public static boolean isAvailable() {
        return MorendoEngine.isAvailable();
    }

    /**
     * Loads a rule base: the rules and facts every session opened on it starts with.  Call this
     * once for each rule base, from <code>KissInit.groovy</code>.
     * <br><br>
     * The files are read in order into one base.  A file is named relative to the back-end
     * directory, or by an absolute path.  Base facts are written in <code>deffacts</code>.
     * <br><br>
     * An error in a file, a missing file and a missing Morendo jar are all reported here, at
     * start-up.  A change to a file takes effect when the server is restarted.
     *
     * @param label the name services open the base by
     * @param files one or more rule files
     * @throws RuleException if rules cannot be used or a file has an error
     */
    public static void load(String label, String... files) {
        RuleFiles.load(label, files);
    }

    // ---- opening

    /**
     * Opens a session on a rule base, for a request that uses the database.  Records added to
     * the session follow their rows: {@link Record#update()} changes the fact,
     * {@link Record#delete()} removes it, and {@link Connection#rollback()} puts the session back
     * to the base facts.
     *
     * @param db the request's database connection
     * @param label the label the base was loaded under
     * @return the new session
     * @throws RuleException if no base was loaded under the label, or rules cannot be used
     */
    public static RuleSession open(Connection db, String label) {
        final RuleSession session = new RuleSession(db, label);
        RequestCleanup.add(session);
        if (db != null)
            db.addListener(session.listener);
        return session;
    }

    /**
     * Opens a session on a rule base, for a request that uses no database.
     *
     * @param label the label the base was loaded under
     * @return the new session
     * @throws RuleException if no base was loaded under the label
     */
    public static RuleSession open(String label) {
        return open(null, label);
    }

    // ---- the session's own rules

    /**
     * Adds a file of rules, and of facts in <code>deffacts</code>, to this session only.  The
     * file is read again whenever it has changed, so an edited file takes effect at the next
     * request.
     * <br><br>
     * A session's own rules are added before its first fact.
     *
     * @param file the rule file, relative to the back-end directory or absolute
     * @return this session
     * @throws RuleException if a fact was already added, or the file does not exist
     */
    public RuleSession addRuleFile(String file) {
        beforeFacts();
        final String path = RuleFiles.resolve(file);
        if (!new java.io.File(path).isFile())
            throw new RuleException("Rule file " + path + " does not exist.");
        own.add(new RuleFiles.Source(path, null));
        return this;
    }

    /**
     * Adds rules given as text to this session only.
     * <br><br>
     * A session's own rules are added before its first fact.
     *
     * @param text one or more rules, as they would be written in a rule file
     * @return this session
     * @throws RuleException if a fact was already added
     */
    public RuleSession addRules(String text) {
        beforeFacts();
        if (text != null && !text.trim().isEmpty())
            own.add(new RuleFiles.Source(null, text));
        return this;
    }

    private void beforeFacts() {
        checkOpen();
        if (engine != null)
            throw new RuleException("A session's own rules must be added before its first fact is added "
                    + "and before its rules are run.");
    }

    // ---- facts

    /**
     * Adds rows as facts, named after the table they were read from.  It takes what
     * <code>fetchOne</code> and <code>fetchAll</code> return: a {@link Record} or a list of them.
     * A null adds nothing.
     * <br><br>
     * The name is the table of the query's first column, which for a query of one table is that
     * table.  Give a join a name with {@link #add(String, Object)}.
     *
     * @param rows a Record or a list of Records
     * @param <T> the type given
     * @return what was given, so the program can go on using it
     * @throws RuleException if a record has no table name, or a column the rules use is missing
     * @see #add(String, Object)
     */
    public <T> T add(T rows) {
        return add(null, rows);
    }

    /**
     * Adds rows as facts of the given name.  It takes a {@link Record}, a list of them, or a
     * <code>Map</code> for a fact that does not come from a query.  A null adds nothing.
     * <br><br>
     * Each row becomes one fact.  The columns go to the slots of the same name; a column no rule
     * uses is ignored, and a column the rules use but the row lacks is an error.  In a map every
     * key must be a slot the rules use, and a slot that is not given is empty.
     * <br><br>
     * Adding a fact runs no rule.  Adding a Record a second time brings its fact up to date.
     * A name no rule uses is ignored, with a warning in the log.
     *
     * @param name the name the rules know these facts by
     * @param rows a Record, a list of Records, or a Map
     * @param <T> the type given
     * @return what was given, so the program can go on using it
     * @throws RuleException if a column the rules use is missing, or a value cannot be a fact value
     */
    public <T> T add(String name, T rows) {
        checkOpen();
        if (rows == null)
            return null;
        if (rows instanceof Record)
            addRecord(name, (Record) rows);
        else if (rows instanceof Map)
            addMap(name, (Map<?, ?>) rows);
        else if (rows instanceof Iterable) {
            for (Object each : (Iterable<?>) rows)
                if (each instanceof Record)
                    addRecord(name, (Record) each);
                else if (each instanceof Map)
                    addMap(name, (Map<?, ?>) each);
                else if (each != null)
                    throw notRows(each);
        } else
            throw notRows(rows);
        return rows;
    }

    private static RuleException notRows(Object given) {
        return new RuleException("add takes a Record, a list of Records or a Map, not a "
                + given.getClass().getName() + ".");
    }

    private void addRecord(String name, Record rec) {
        if (name == null) {
            name = rec.getTableName();
            if (name == null || name.isEmpty())
                throw new RuleException("This record has no table name; give add a fact name.");
        }
        final Object e = engine();
        final List<String> slots = slots(name);
        if (slots.isEmpty()) {
            warnUnused(name);
            return;
        }
        final Map<String, Object> columns = rec.getAllColumns();
        final Map<String, Object> values = new LinkedHashMap<>();
        for (String slot : slots) {
            if (slot.equals(RuleFiles.ROW))
                continue;
            if (!columns.containsKey(slot))
                throw new RuleException("The rules use slot " + slot + " of " + name
                        + ", but the row added has no column of that name.");
            values.put(slot, factValue(columns.get(slot), name, slot));
        }
        final Tracked had = tracked.get(rec);
        if (had != null && had.name.equals(name))
            had.fact = MorendoEngine.modifyFact(e, had.fact, values);
        else {
            if (slots.contains(RuleFiles.ROW))
                values.put(RuleFiles.ROW, ++row);
            tracked.put(rec, new Tracked(name, MorendoEngine.assertFact(e, name, values)));
        }
    }

    private void addMap(String name, Map<?, ?> map) {
        if (name == null || name.isEmpty())
            throw new RuleException("A fact added from a map needs a name: add(name, map).");
        final Object e = engine();
        final List<String> slots = slots(name);
        if (slots.isEmpty()) {
            warnUnused(name);
            return;
        }
        final Map<String, Object> values = new LinkedHashMap<>();
        for (Map.Entry<?, ?> entry : map.entrySet()) {
            final String slot = String.valueOf(entry.getKey());
            if (slot.equals(RuleFiles.ROW) || !slots.contains(slot))
                throw new RuleException("No rule uses slot " + slot + " of " + name + ".");
            values.put(slot, factValue(entry.getValue(), name, slot));
        }
        if (slots.contains(RuleFiles.ROW))
            values.put(RuleFiles.ROW, ++row);
        MorendoEngine.assertFact(e, name, values);
    }

    /**
     * Runs the rules that are waiting, then returns the facts of the given name: conclusions the
     * rules reached, or facts that were added.  Each fact is a map from slot name to value.  The
     * list is a copy, so the service may write to the database and add facts while going through
     * it.
     * <br><br>
     * A name no rule uses gives an empty list, with a warning in the log.
     *
     * @param name the name of the facts wanted
     * @return the facts, in the order they were made
     * @throws RuleException if a rule's action fails
     */
    public List<Map<String, Object>> getFacts(String name) {
        checkOpen();
        final Object e = engine();
        MorendoEngine.fire(e);
        final List<Map<String, Object>> facts = new ArrayList<>();
        if (slots(name).isEmpty()) {
            warnUnused(name);
            return facts;
        }
        for (Map<String, Object> fact : MorendoEngine.getFactValues(e, name)) {
            final Map<String, Object> copy = new LinkedHashMap<>(fact);
            copy.remove(RuleFiles.ROW);
            facts.add(copy);
        }
        return facts;
    }

    /**
     * Runs the rules that are waiting.  {@link #getFacts(String)} does this itself; this method
     * is for rules whose effect is something other than a fact the service asks for.
     *
     * @return the number of rules that ran
     * @throws RuleException if a rule's action fails
     */
    public int fire() {
        checkOpen();
        return MorendoEngine.fire(engine());
    }

    /**
     * Runs the rules that are waiting, but no more than a given number of them.
     *
     * @param max the most rules to run
     * @return the number of rules that ran
     * @throws RuleException if a rule's action fails
     */
    public int fire(int max) {
        checkOpen();
        return MorendoEngine.fire(engine(), max);
    }

    /**
     * Returns the Morendo engine of this session (an <code>org.morendo.rete.Rete</code>), for a
     * program that needs more of Morendo than this class offers.  Facts changed through the
     * engine are not followed by this session.
     *
     * @return the engine
     */
    public Object getEngine() {
        checkOpen();
        return engine();
    }

    /**
     * Closes the session and frees its engine.  Kiss calls this when the service or cron job
     * ends, so a service does not need to; it may, to free the memory earlier.  Closing twice
     * has no effect.
     */
    @Override
    public void close() {
        if (closed)
            return;
        closed = true;
        RequestCleanup.remove(this);
        if (db != null)
            db.removeListener(listener);
        tracked.clear();
        if (engine != null) {
            final Object e = engine;
            engine = null;
            MorendoEngine.close(e);
        }
    }

    // ---- internals

    private void checkOpen() {
        if (closed)
            throw new RuleException("This rule session is closed.");
    }

    /** The engine, built at first use, and reset first if the connection was rolled back. */
    private Object engine() {
        if (engine == null) {
            final Object ruleBase = own.isEmpty() ? base : RuleFiles.extended(label, base, own);
            engine = RuleFiles.newEngine(ruleBase);
            MorendoEngine.addPrintWriter(engine, "kiss", new LogWriter());
            needsReset = false;
        } else if (needsReset) {
            needsReset = false;
            MorendoEngine.reset(engine);
        }
        return engine;
    }

    private List<String> slots(String name) {
        List<String> slots = slotCache.get(name);
        if (slots == null) {
            slots = MorendoEngine.getSlotNames(engine(), name);
            slotCache.put(name, slots);
        }
        return slots;
    }

    private void warnUnused(String name) {
        if (warned.add(name))
            logger.warn("Rule base " + label + ": no rule uses facts named " + name + "; they are ignored.");
    }

    private void updated(Record rec, List<String> changedColumns) {
        final Tracked had = closed ? null : tracked.get(rec);
        if (had == null)
            return;
        final List<String> slots = slots(had.name);
        final Map<String, Object> columns = rec.getAllColumns();
        final Map<String, Object> values = new LinkedHashMap<>();
        for (String column : changedColumns)
            if (slots.contains(column) && !column.equals(RuleFiles.ROW))
                values.put(column, factValue(columns.get(column), had.name, column));
        if (!values.isEmpty())
            had.fact = MorendoEngine.modifyFact(engine(), had.fact, values);
    }

    private void deleted(Record rec) {
        final Tracked had = closed ? null : tracked.remove(rec);
        if (had != null && engine != null)
            MorendoEngine.retractFact(engine, had.fact);
    }

    /** After a rollback the session goes back to the base facts, at its next use. */
    private void rolledBackNow() {
        tracked.clear();
        if (engine != null)
            needsReset = true;
    }

    /** A column's value as a fact holds it, by its Java type alone. */
    private static Object factValue(Object value, String name, String slot) {
        if (value == null || value instanceof Number || value instanceof String
                || value instanceof Boolean || value instanceof Instant)
            return value;
        if (value instanceof Character)
            return value.toString();
        if (value instanceof java.sql.Date)
            return dateInt(((java.sql.Date) value).toLocalDate());
        if (value instanceof LocalDate)
            return dateInt((LocalDate) value);
        if (value instanceof java.sql.Time)
            return timeInt(((java.sql.Time) value).toLocalTime());
        if (value instanceof LocalTime)
            return timeInt((LocalTime) value);
        if (value instanceof java.util.Date)        // a Timestamp, or any other date with a time
            return Instant.ofEpochMilli(((java.util.Date) value).getTime());
        if (value instanceof LocalDateTime)
            return ((LocalDateTime) value).atZone(ZoneId.systemDefault()).toInstant();
        if (value instanceof ZonedDateTime)
            return ((ZonedDateTime) value).toInstant();
        if (value instanceof OffsetDateTime)
            return ((OffsetDateTime) value).toInstant();
        throw new RuleException("Column " + slot + " of " + name + " holds a " + value.getClass().getName()
                + ", which cannot be a fact value.");
    }

    /** A date as Kiss keeps it in an integer: YYYYMMDD. */
    private static int dateInt(LocalDate date) {
        return date.getYear() * 10000 + date.getMonthValue() * 100 + date.getDayOfMonth();
    }

    /** A time as Kiss keeps it in an integer: HHMM. */
    private static int timeInt(LocalTime time) {
        return time.getHour() * 100 + time.getMinute();
    }

    /**
     * What the rules print goes where a service's own <code>println</code> goes, the server's
     * standard output (catalina.out), a line at a time.  It is not sent through the logger,
     * whose default level would hide it.
     */
    private static final class LogWriter extends Writer {
        private final StringBuilder line = new StringBuilder();

        @Override
        public void write(char[] chars, int offset, int length) {
            for (int i = offset; i < offset + length; i++) {
                final char c = chars[i];
                if (c == '\n')
                    print();
                else if (c != '\r')
                    line.append(c);
            }
        }

        /** A line is printed when it ends, not when the engine flushes part of one. */
        @Override
        public void flush() {
        }

        @Override
        public void close() {
            if (line.length() > 0)
                print();
        }

        private void print() {
            System.out.println(line);
            line.setLength(0);
        }
    }
}
