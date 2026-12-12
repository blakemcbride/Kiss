package org.kissweb.rules;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledIfSystemProperty;
import org.junit.jupiter.api.io.TempDir;
import org.kissweb.RequestCleanup;
import org.kissweb.database.Connection;
import org.kissweb.database.Record;

import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.DriverManager;
import java.sql.Statement;
import java.time.Instant;
import java.util.List;
import java.util.Map;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.*;
import static org.junit.jupiter.api.Assumptions.assumeTrue;

/**
 * {@link RuleSession} against PostgreSQL, for what SQLite cannot show: the Java types a real
 * database returns for dates, times, timestamps, numerics and booleans, and how they reach the
 * rules.
 * <br><br>
 * <b>Disabled by default</b>, like the other PostgreSQL tests: it needs a reachable server and
 * creates and drops a throwaway schema of its own (named with a random UUID).  Enable it with
 * {@code -Dkiss.test.postgres=true}; {@code -Dkiss.test.postgres.url}, {@code .user} and
 * {@code .password} override the defaults, which connect to the local {@code postgres} database.
 * It also needs the Morendo jar in {@code libs}.
 */
@EnabledIfSystemProperty(named = "kiss.test.postgres", matches = "true")
class RuleSessionPostgresTest {

    @TempDir
    Path dir;

    private String schema;
    private Connection db;
    private java.sql.Connection raw;

    @BeforeEach
    void setUp() throws Exception {
        String url = System.getProperty("kiss.test.postgres.url", "jdbc:postgresql://localhost/postgres");
        String user = System.getProperty("kiss.test.postgres.user", "postgres");
        String password = System.getProperty("kiss.test.postgres.password", "");
        Class.forName("org.postgresql.Driver");
        raw = DriverManager.getConnection(url, user, password);
        raw.setAutoCommit(true);
        schema = "kiss_test_rules_" + UUID.randomUUID().toString().replace("-", "_");
        try (Statement st = raw.createStatement()) {
            st.execute("CREATE SCHEMA " + schema);
            st.execute("set search_path to " + schema);
            st.execute("CREATE TABLE invoice (invoice_id INTEGER PRIMARY KEY, due DATE, cutoff TIME,"
                    + " created TIMESTAMP, stamped TIMESTAMPTZ, total NUMERIC(10,2), paid BOOLEAN,"
                    + " memo TEXT, scan BYTEA)");
            st.execute("INSERT INTO invoice VALUES (1, '2026-01-15', '14:30:00', '2026-01-02 03:04:05',"
                    + " '2026-01-02 03:04:05+00', 1250.50, false, 'first', null)");
            st.execute("INSERT INTO invoice VALUES (2, '2027-06-30', '09:05:00', '2026-02-02 00:00:00',"
                    + " '2026-02-02 00:00:00+00', 80.00, true, null, '\\x0102')");
        }
        raw.setAutoCommit(false);
        db = new Connection(raw);
        RuleFiles.clear();
    }

    @AfterEach
    void tearDown() throws Exception {
        RequestCleanup.run();
        RuleFiles.clear();
        if (raw != null) {
            try {
                raw.rollback();
                raw.setAutoCommit(true);
                try (Statement st = raw.createStatement()) {
                    st.execute("DROP SCHEMA IF EXISTS " + schema + " CASCADE");
                }
            } finally {
                raw.close();
            }
        }
    }

    private void load(String label, String rules) throws Exception {
        assumeTrue(RuleSession.isAvailable(), "the Morendo jar is not in libs");
        Path p = dir.resolve(label + ".clp");
        Files.writeString(p, rules);
        RuleSession.load(label, p.toString());
    }

    @Test
    void theTypesPostgresReturnsReachTheRules() throws Exception {
        load("inv",
                "(defrule overdue (invoice (invoice_id ?id) (due ?d&:(< ?d 20260701)) (paid FALSE)) =>"
                + " (assert (overdue (invoice_id ?id) (due ?d))))\n"
                + "(defrule large (invoice (invoice_id ?id) (total ?t&:(> ?t 1000))) =>"
                + " (assert (large (invoice_id ?id))))\n"
                + "(defrule seen (invoice (invoice_id ?id) (cutoff ?c) (created ?cr) (stamped ?s) (memo ?m)) => )\n");
        RuleSession rules = RuleSession.open(db, "inv");
        List<Record> invoices = rules.add(db.fetchAll("select invoice_id, due, cutoff, created, stamped, total, paid, memo"
                + " from invoice order by invoice_id"));

        List<Map<String, Object>> facts = rules.getFacts("invoice");
        Map<String, Object> one = facts.get(0);
        assertEquals(20260115L, ((Number) one.get("due")).longValue());          // DATE -> YYYYMMDD
        assertEquals(1430L, ((Number) one.get("cutoff")).longValue());           // TIME -> HHMM
        assertTrue(one.get("created") instanceof Instant, String.valueOf(one.get("created")));
        assertEquals(Instant.parse("2026-01-02T03:04:05Z"), one.get("stamped")); // TIMESTAMPTZ -> Instant
        assertEquals(0, new java.math.BigDecimal("1250.50").compareTo(new java.math.BigDecimal(one.get("total").toString())));
        assertEquals(Boolean.FALSE, one.get("paid"));
        assertEquals("first", one.get("memo"));
        assertNull(facts.get(1).get("memo"));                                    // NULL -> nil -> null

        assertEquals(1, rules.getFacts("overdue").size());
        assertEquals(1L, ((Number) rules.getFacts("overdue").get(0).get("invoice_id")).longValue());
        assertEquals(1, rules.getFacts("large").size());

        // an update of a date column reaches the fact
        invoices.get(1).set("due", java.sql.Date.valueOf("2026-03-01"));
        invoices.get(1).set("paid", false);
        invoices.get(1).update();
        assertEquals(2, rules.getFacts("overdue").size());
        invoices.get(0).delete();
        assertEquals(1, rules.getFacts("invoice").size());
        db.rollback();
        assertEquals(0, rules.getFacts("invoice").size());
        assertEquals(2, db.fetchAll("select invoice_id from invoice").size());
    }

    @Test
    void aBinaryColumnTheRulesUseIsAnErrorNamingIt() throws Exception {
        load("scan", "(defrule r (invoice (invoice_id ?id) (scan ?s)) => )\n");
        RuleSession rules = RuleSession.open(db, "scan");
        RuleException e = assertThrows(RuleException.class,
                () -> rules.add(db.fetchAll("select invoice_id, scan from invoice where invoice_id = 2")));
        assertTrue(e.getMessage().contains("Column scan of invoice"), e.getMessage());
    }
}
