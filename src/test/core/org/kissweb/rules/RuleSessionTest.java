package org.kissweb.rules;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.kissweb.RequestCleanup;
import org.kissweb.database.Connection;
import org.kissweb.database.Record;

import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.DriverManager;
import java.sql.Statement;
import java.time.Instant;
import java.time.LocalDate;
import java.time.LocalTime;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.*;
import static org.junit.jupiter.api.Assumptions.assumeFalse;
import static org.junit.jupiter.api.Assumptions.assumeTrue;

/**
 * Tests for {@link RuleSession}.  All but the last need the Morendo jar and skip themselves
 * without it; the last runs only without it.  The database is an in-memory SQLite one.
 */
class RuleSessionTest {

    private static final String SALES =
            ";; base facts and rules; no templates\n"
            + "(deffacts levels (level (minimum 1000) (percent 5)))\n"
            + "(defrule large-order\n"
            + "  (level (minimum ?min) (percent ?p))\n"
            + "  (orders (order_id ?id) (amount ?a&:(>= ?a ?min)))\n"
            + "=>\n"
            + "  (assert (discount (order_id ?id) (percent ?p))))\n"
            + "(defrule over-credit-limit\n"
            + "  (customer (customer_id ?c) (credit_limit ?max))\n"
            + "  (orders (order_id ?id) (customer_id ?c) (amount ?a&:(> ?a ?max)))\n"
            + "=>\n"
            + "  (assert (hold (order_id ?id) (reason \"over credit limit\"))))\n"
            + "(defrule no-orders\n"
            + "  (customer (customer_id ?c))\n"
            + "  (not (orders (customer_id ?c)))\n"
            + "=>\n"
            + "  (assert (notice (customer_id ?c))))\n";

    @TempDir
    Path dir;

    private java.sql.Connection raw;
    private Connection db;

    @BeforeEach
    void setUp() throws Exception {
        Class.forName("org.sqlite.JDBC");
        raw = DriverManager.getConnection("jdbc:sqlite::memory:");
        try (Statement st = raw.createStatement()) {
            st.execute("create table customer (customer_id integer primary key, name varchar(20), credit_limit integer)");
            st.execute("create table orders (order_id integer primary key, customer_id integer, amount integer, note varchar(20))");
            st.execute("insert into customer values (1, 'Acme', 2000)");
            st.execute("insert into customer values (2, 'Bolt', 9000)");
            st.execute("insert into orders values (10, 1, 1500, null)");
            st.execute("insert into orders values (11, 1, 2500, 'big')");
            st.execute("insert into orders values (12, 1, 300, null)");
        }
        raw.setAutoCommit(false);
        db = new Connection(raw);
        RuleFiles.clear();
    }

    @AfterEach
    void tearDown() throws Exception {
        RequestCleanup.run();
        raw.close();
        RuleFiles.clear();
    }

    private String file(String name, String text) throws Exception {
        Path p = dir.resolve(name);
        Files.writeString(p, text);
        return p.toString();
    }

    private void loadSales() throws Exception {
        assumeTrue(RuleSession.isAvailable(), "the Morendo jar is not in libs");
        RuleSession.load("sales", file("sales.clp", SALES));
    }

    private static Map<String, Object> map(Object... pairs) {
        Map<String, Object> m = new LinkedHashMap<>();
        for (int i = 0; i < pairs.length; i += 2)
            m.put((String) pairs[i], pairs[i + 1]);
        return m;
    }

    /** One slot of every fact, as longs where they are whole numbers, sorted. */
    private static List<Object> column(List<Map<String, Object>> facts, String slot) {
        List<Object> values = new ArrayList<>();
        for (Map<String, Object> fact : facts) {
            Object v = fact.get(slot);
            values.add(v instanceof Number ? (Object) ((Number) v).longValue() : v);
        }
        values.sort((a, b) -> a instanceof Long && b instanceof Long ? Long.compare((Long) a, (Long) b) : 0);
        return values;
    }

    // ---- the worked example

    @Test
    void rowsBecomeFactsAndGetFactsRunsTheRules() throws Exception {
        loadSales();
        RuleSession rules = RuleSession.open(db, "sales");
        Record customer = rules.add(db.fetchOne("select * from customer where customer_id = ?", 1));
        List<Record> orders = rules.add(db.fetchAll("select * from orders where customer_id = ? order by order_id", 1));
        assertEquals("Acme", customer.getString("name"));         // add returns what it was given
        assertEquals(3, orders.size());

        assertEquals(List.of(10L, 11L), column(rules.getFacts("discount"), "order_id"));
        List<Map<String, Object>> holds = rules.getFacts("hold");
        assertEquals(1, holds.size());
        assertEquals(11L, ((Number) holds.get(0).get("order_id")).longValue());
        assertEquals("over credit limit", holds.get(0).get("reason"));
        assertFalse(holds.get(0).containsKey("_row"));            // Kiss's own slot is left out
        assertEquals(List.of(), rules.getFacts("notice"));
        // a base fact
        assertEquals(List.of(1000L), column(rules.getFacts("level"), "minimum"));
    }

    @Test
    void aQueryThatFindsNothingStillLetsRulesAboutItsAbsenceRun() throws Exception {
        loadSales();
        RuleSession rules = RuleSession.open(db, "sales");
        rules.add(db.fetchOne("select * from customer where customer_id = ?", 2));
        assertEquals(0, rules.add(db.fetchAll("select * from orders where customer_id = ?", 2)).size());
        assertNull(rules.add(db.fetchOne("select * from orders where order_id = ?", 999)));
        assertEquals(List.of(2L), column(rules.getFacts("notice"), "customer_id"));
    }

    @Test
    void addingFactsRunsNoRuleAndFireCountsThem() throws Exception {
        loadSales();
        RuleSession rules = RuleSession.open(db, "sales");
        rules.add(db.fetchAll("select * from orders"));
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> before = (List<Map<String, Object>>) rules.getEngine().getClass()
                .getMethod("getFactValues", String.class).invoke(rules.getEngine(), "discount");
        assertEquals(0, before.size());                           // nothing has run yet
        assertEquals(1, rules.fire(1));
        assertEquals(1, rules.fire());
        assertEquals(0, rules.fire());
        assertEquals(2, rules.getFacts("discount").size());
    }

    // ---- names and columns

    @Test
    void theNameDefaultsToTheTableAndAJoinOrAMapIsGivenOne() throws Exception {
        assumeTrue(RuleSession.isAvailable());
        RuleSession.load("j", file("j.clp",
                "(defrule r (line (order_id ?o) (name ?n) (total ?t)) (request (kind rush)) =>"
                + " (assert (seen (order_id ?o) (name ?n))))"));
        RuleSession rules = RuleSession.open(db, "j");
        rules.add("line", db.fetchAll("select o.order_id, c.name, o.amount * 2 total from orders o"
                + " join customer c on c.customer_id = o.customer_id order by o.order_id"));
        assertEquals("rush", rules.add("request", map("kind", "rush")).get("kind"));
        List<Map<String, Object>> seen = rules.getFacts("seen");
        assertEquals(3, seen.size());
        assertEquals("Acme", seen.get(0).get("name"));

        assertTrue(assertThrows(RuleException.class, () -> rules.add(map("kind", "rush")))
                .getMessage().contains("needs a name"));
        assertTrue(assertThrows(RuleException.class, () -> rules.add("request", map("kindd", "rush")))
                .getMessage().contains("kindd"));
        assertTrue(assertThrows(RuleException.class, () -> rules.add("orders"))
                .getMessage().contains("java.lang.String"));
    }

    @Test
    void aColumnTheRulesUseMustBeInTheRowAndOthersAreIgnored() throws Exception {
        loadSales();
        RuleSession rules = RuleSession.open(db, "sales");
        // note is a column no rule uses: ignored
        rules.add(db.fetchAll("select * from orders"));
        RuleException e = assertThrows(RuleException.class,
                () -> rules.add(db.fetchAll("select order_id, amount from orders")));
        assertTrue(e.getMessage().contains("customer_id") && e.getMessage().contains("orders"), e.getMessage());
    }

    @Test
    void aNameNoRuleUsesIsIgnored() throws Exception {
        loadSales();
        RuleSession rules = RuleSession.open(db, "sales");
        rules.add("audit", db.fetchAll("select * from orders"));
        rules.add("nothing", map("a", 1));
        assertEquals(List.of(), rules.getFacts("audit"));
        assertEquals(List.of(), rules.getFacts("discount"));
    }

    @Test
    void rowsWithEqualValuesAreSeparateFactsAndEqualConclusionsMerge() throws Exception {
        assumeTrue(RuleSession.isAvailable());
        RuleSession.load("e", file("e.clp",
                "(defrule r (orders (amount ?a)) => (assert (amount-seen (amount ?a))))"));
        try (Statement st = raw.createStatement()) {
            st.execute("insert into orders values (13, 2, 300, null)");
        }
        RuleSession rules = RuleSession.open(db, "e");
        rules.add(db.fetchAll("select amount from orders where amount = 300"));
        assertEquals(2, rules.getFacts("orders").size());
        assertEquals(1, rules.getFacts("amount-seen").size());
    }

    // ---- keeping facts in step

    @Test
    void anUpdateOrDeleteOfAnAddedRecordChangesItsFactAndRunsNoRule() throws Exception {
        loadSales();
        RuleSession rules = RuleSession.open(db, "sales");
        List<Record> orders = rules.add(db.fetchAll("select * from orders order by order_id"));
        Record other = db.fetchOne("select * from orders where order_id = 12");   // not added

        orders.get(2).set("amount", 5000);          // order 12: 300 -> 5000
        orders.get(2).update();
        orders.get(0).delete();                     // order 10
        other.set("amount", 1);
        other.update();                             // another Record of the same row: no effect
        assertEquals(List.of(11L, 12L), column(rules.getFacts("orders"), "order_id"));
        assertEquals(List.of(11L, 12L), column(rules.getFacts("discount"), "order_id"));

        // the same Record added again is brought up to date, not added twice
        orders.get(1).set("amount", 10);
        rules.add(orders.get(1));
        assertEquals(2, rules.getFacts("orders").size());
        assertEquals(List.of(10L, 5000L), column(rules.getFacts("orders"), "amount"));

        // an update of a column no rule uses changes nothing
        orders.get(1).set("note", "x");
        orders.get(1).update();
        assertEquals(0, rules.fire());
    }

    @Test
    void aRollbackPutsTheSessionBackToTheBaseFacts() throws Exception {
        loadSales();
        RuleSession rules = RuleSession.open(db, "sales");
        List<Record> orders = rules.add(db.fetchAll("select * from orders order by order_id"));
        assertEquals(2, rules.getFacts("discount").size());
        orders.get(0).delete();
        db.rollback();
        assertEquals(List.of(), rules.getFacts("orders"));
        assertEquals(List.of(), rules.getFacts("discount"));
        assertEquals(1, rules.getFacts("level").size());
        // the service adds again what it still needs
        rules.add(orders);
        assertEquals(3, rules.getFacts("orders").size());
        assertEquals(2, rules.getFacts("discount").size());
        // a rollback before anything was added is harmless
        RuleSession fresh = RuleSession.open(db, "sales");
        db.rollback();
        assertEquals(List.of(), fresh.getFacts("discount"));
    }

    // ---- values

    @Test
    void valuesAreConvertedByTheirJavaType() throws Exception {
        assumeTrue(RuleSession.isAvailable());
        RuleSession.load("v", file("v.clp",
                "(defrule r (v (n ?n) (t ?t) (b ?b) (d ?d) (ld ?ld) (tm ?tm) (lt ?lt) (ts ?ts) (z ?z)) => )\n"
                + "(defrule early (v (d ?d&:(< ?d 20210101))) => (assert (early (d ?d))))"));
        RuleSession rules = RuleSession.open("v");
        rules.add("v", map("n", 7, "t", "text", "b", true,
                "d", java.sql.Date.valueOf("2020-01-02"), "ld", LocalDate.of(2026, 12, 31),
                "tm", java.sql.Time.valueOf("14:05:59"), "lt", LocalTime.of(9, 30),
                "ts", java.sql.Timestamp.valueOf("2020-01-02 03:04:05"), "z", null));
        Map<String, Object> v = rules.getFacts("v").get(0);
        assertEquals(7L, ((Number) v.get("n")).longValue());
        assertEquals("text", v.get("t"));
        assertEquals(Boolean.TRUE, v.get("b"));
        assertEquals(20200102L, ((Number) v.get("d")).longValue());
        assertEquals(20261231L, ((Number) v.get("ld")).longValue());
        assertEquals(1405L, ((Number) v.get("tm")).longValue());
        assertEquals(930L, ((Number) v.get("lt")).longValue());
        assertEquals(Instant.ofEpochMilli(java.sql.Timestamp.valueOf("2020-01-02 03:04:05").getTime()), v.get("ts"));
        assertNull(v.get("z"));
        assertEquals(1, rules.getFacts("early").size());           // < works on a date

        RuleException e = assertThrows(RuleException.class, () -> rules.add("v", map("n", new byte[] {1})));
        assertTrue(e.getMessage().contains("Column n of v"), e.getMessage());
    }

    // ---- loading

    @Test
    void aBaseOfSeveralFilesAndTwoBases() throws Exception {
        assumeTrue(RuleSession.isAvailable());
        String common = file("common.clp", "(deffacts c (level (minimum 100)))\n");
        String a = file("a.clp", "(defrule a (level (minimum ?m)) (orders (amount ?x&:(>= ?x ?m))) => (assert (a-hit (amount ?x))))\n");
        String b = file("b.clp", "(defrule b (level (minimum ?m)) => (assert (b-hit (minimum ?m))))\n");
        RuleSession.load("a", common, a);
        RuleSession.load("b", common, b);
        RuleSession ra = RuleSession.open(db, "a");
        RuleSession rb = RuleSession.open("b");
        ra.add(db.fetchAll("select * from orders"));
        assertEquals(3, ra.getFacts("a-hit").size());
        assertEquals(List.of(), ra.getFacts("b-hit"));
        assertEquals(1, rb.getFacts("b-hit").size());
    }

    @Test
    void errorsInLoadingAreReportedByLoad() throws Exception {
        assumeTrue(RuleSession.isAvailable());
        assertTrue(assertThrows(RuleException.class, () -> RuleSession.load("x", dir.resolve("none.clp").toString()))
                .getMessage().contains("does not exist"));
        String bad = file("bad.clp", "(defrule r (orders (amount ?a) => )");
        RuleException e = assertThrows(RuleException.class, () -> RuleSession.load("x", bad));
        assertTrue(e.getMessage().contains("bad.clp"), e.getMessage());
        String loose = file("loose.clp", "(deftemplate p (slot a))\n(assert (p (a 1)))\n");
        assertTrue(assertThrows(RuleException.class, () -> RuleSession.load("x", loose))
                .getMessage().contains("deffacts"));
        assertTrue(assertThrows(RuleException.class, () -> RuleSession.load("x")).getMessage().contains("at least one"));
        assertTrue(assertThrows(RuleException.class, () -> RuleSession.open(db, "x"))
                .getMessage().contains("No rule base named x"));
    }

    @Test
    void anErrorInARulesActionIsThrownByTheCallThatRanIt() throws Exception {
        assumeTrue(RuleSession.isAvailable());
        RuleSession.load("f", file("f.clp", "(defrule r (orders (amount ?a)) => (assert (bad (v (/ ?a 0)))))"));
        RuleSession rules = RuleSession.open(db, "f");
        rules.add(db.fetchAll("select * from orders where order_id = 10"));
        assertThrows(RuleException.class, () -> rules.getFacts("bad"));
    }

    // ---- a session's own rules

    @Test
    void aSessionAddsItsOwnRulesBeforeItsFacts() throws Exception {
        loadSales();
        String rush = file("rush.clp",
                "(deffacts r (rate (pct 2)))\n"
                + "(defrule rush (request (type rush)) (orders (order_id ?id)) (rate (pct ?p)) =>"
                + " (assert (expedite (order_id ?id) (pct ?p))))");
        RuleSession rules = RuleSession.open(db, "sales");
        rules.addRuleFile(rush).addRules("(defrule noted (expedite (order_id ?id)) => (assert (noted (order_id ?id))))");
        rules.add(db.fetchAll("select * from orders"));
        rules.add("request", map("type", "rush"));
        assertEquals(3, rules.getFacts("expedite").size());
        assertEquals(3, rules.getFacts("noted").size());
        assertEquals(2, rules.getFacts("discount").size());         // the base's rules too
        assertTrue(assertThrows(RuleException.class, () -> rules.addRules("(defrule x (orders) => )"))
                .getMessage().contains("before its first fact"));

        // another session on the base has none of it
        RuleSession plain = RuleSession.open(db, "sales");
        plain.add(db.fetchAll("select * from orders"));
        assertEquals(List.of(), plain.getFacts("expedite"));

        // a changed file takes effect at the next session
        Files.writeString(Path.of(rush),
                "(defrule rush (request (type rush)) (orders (order_id ?id&:(> ?id 10))) =>"
                + " (assert (expedite (order_id ?id) (pct 0))))");
        assertTrue(Path.of(rush).toFile().setLastModified(System.currentTimeMillis() + 5000));
        RuleSession next = RuleSession.open(db, "sales");
        next.addRuleFile(rush);
        next.add(db.fetchAll("select * from orders"));
        next.add("request", map("type", "rush"));
        assertEquals(2, next.getFacts("expedite").size());

        assertTrue(assertThrows(RuleException.class,
                () -> RuleSession.open("sales").addRuleFile(dir.resolve("no.clp").toString()))
                .getMessage().contains("does not exist"));
    }

    // ---- closing

    @Test
    void theEndOfTheRequestClosesTheSessionAndLeavesTheConnectionAsItWas() throws Exception {
        loadSales();
        RuleSession rules = RuleSession.open(db, "sales");
        List<Record> orders = rules.add(db.fetchAll("select * from orders order by order_id"));
        assertEquals(2, rules.getFacts("discount").size());
        RequestCleanup.run();                                       // what Kiss does when a service ends
        assertTrue(assertThrows(RuleException.class, () -> rules.getFacts("discount")).getMessage().contains("closed"));
        rules.close();                                              // again: nothing
        // the connection has no listener left, and records behave as ever
        orders.get(0).set("amount", 1);
        orders.get(0).update();
        orders.get(1).delete();
        db.rollback();
        // a second request on the same thread starts clean
        RuleSession second = RuleSession.open(db, "sales");
        assertEquals(List.of(), second.getFacts("orders"));
        second.close();
        RequestCleanup.run();
    }

    @Test
    void manyThreadsOpenSessionsOnOneBaseAtOnce() throws Exception {
        loadSales();
        final int threads = 8, rounds = 10;
        final AtomicInteger good = new AtomicInteger();
        final List<Throwable> errors = Collections.synchronizedList(new ArrayList<>());
        List<Thread> all = new ArrayList<>();
        for (int t = 0; t < threads; t++) {
            final int n = t;
            Thread thread = new Thread(() -> {
                try {
                    for (int r = 0; r < rounds; r++) {
                        RuleSession rules = RuleSession.open("sales");
                        Map<String, Object> order = new HashMap<>();
                        order.put("order_id", n * 100 + r);
                        order.put("customer_id", n);
                        order.put("amount", n % 2 == 0 ? 5000 : 10);
                        rules.add("orders", order);
                        if (rules.getFacts("discount").size() == (n % 2 == 0 ? 1 : 0)
                                && rules.getFacts("orders").size() == 1)
                            good.incrementAndGet();
                        RequestCleanup.run();
                    }
                } catch (Throwable e) {
                    errors.add(e);
                }
            });
            all.add(thread);
            thread.start();
        }
        for (Thread thread : all)
            thread.join(60000);
        assertEquals(List.of(), errors);
        assertEquals(threads * rounds, good.get());
    }

    // ---- without Morendo

    @Test
    void withoutTheJarLoadSaysWhatIsMissing() {
        assumeFalse(RuleSession.isAvailable(), "the Morendo jar is in libs");
        RuleException e = assertThrows(RuleException.class, () -> RuleSession.load("sales", "rules/sales.clp"));
        assertTrue(e.getMessage().contains("Morendo jar"), e.getMessage());
        assertTrue(assertThrows(RuleException.class, () -> RuleSession.open("sales")).getMessage().contains("No rule base"));
    }
}
