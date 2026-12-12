package org.kissweb.database;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.sql.DriverManager;
import java.sql.Statement;
import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.*;

/**
 * Tests for {@link ConnectionListener}: a listener hears each update, delete and rollback once,
 * and a connection with no listener behaves as it always did.  Runs against an in-memory SQLite
 * database.
 */
class ConnectionListenerTest {

    /** Records what it hears, one line per event. */
    private static class Recorder implements ConnectionListener {
        final List<String> events = new ArrayList<>();

        @Override
        public void recordUpdated(Record rec, List<String> changedColumns) {
            try {
                events.add("updated " + rec.getTableName() + " " + rec.get("id") + " " + changedColumns);
            } catch (Exception e) {
                throw new RuntimeException(e);
            }
        }

        @Override
        public void recordDeleted(Record rec) {
            try {
                events.add("deleted " + rec.getTableName() + " " + rec.get("id"));
            } catch (Exception e) {
                throw new RuntimeException(e);
            }
        }

        @Override
        public void rolledBack(Connection conn) {
            events.add("rolled back");
        }
    }

    private java.sql.Connection raw;
    private Connection db;
    private Recorder heard;

    @BeforeEach
    void setUp() throws Exception {
        Class.forName("org.sqlite.JDBC");
        raw = DriverManager.getConnection("jdbc:sqlite::memory:");
        try (Statement st = raw.createStatement()) {
            st.execute("create table item (id integer primary key, name varchar(20), qty integer)");
            st.execute("insert into item (id, name, qty) values (1, 'one', 10)");
            st.execute("insert into item (id, name, qty) values (2, 'two', 20)");
        }
        raw.setAutoCommit(false);
        db = new Connection(raw);
        heard = new Recorder();
        db.addListener(heard);
    }

    @AfterEach
    void tearDown() throws Exception {
        raw.close();
    }

    private int count() throws Exception {
        return db.fetchOne("select count(*) n from item").getInt("n");
    }

    @Test
    void anUpdateOfAFetchedRecordIsHeardOnceWithTheColumnsThatChanged() throws Exception {
        Record rec = db.fetchOne("select * from item where id = ?", 1);
        rec.set("qty", 11);
        rec.set("name", "uno");
        rec.update();
        assertEquals(1, heard.events.size());
        assertTrue(heard.events.get(0).startsWith("updated item 1 "), heard.events.get(0));
        assertTrue(heard.events.get(0).contains("qty") && heard.events.get(0).contains("name"));
        assertFalse(heard.events.get(0).contains("id,"));
        assertEquals(11, db.fetchOne("select qty from item where id = 1").getInt("qty"));
    }

    @Test
    void anUpdateThatChangesNothingIsNotHeard() throws Exception {
        Record rec = db.fetchOne("select * from item where id = ?", 1);
        rec.update();
        assertEquals(List.of(), heard.events);
        rec.set("qty", 12);
        rec.update();
        rec.update();
        assertEquals(1, heard.events.size());
    }

    @Test
    void anUpdateOfANewRecordIsHeard() throws Exception {
        Record rec = db.newRecord("item");
        rec.set("id", 3);
        rec.set("name", "three");
        rec.set("qty", 30);
        rec.addRecord();
        assertEquals(List.of(), heard.events);          // an insert is not an event
        rec.set("qty", 31);
        rec.update();
        assertEquals(List.of("updated item 3 [qty]"), heard.events);
    }

    @Test
    void aDeleteIsHeardOnceOnBothPaths() throws Exception {
        List<Record> all = db.fetchAll("select * from item order by id");
        all.get(0).delete();                             // a fetched record
        assertEquals(List.of("deleted item 1"), heard.events);

        Record rec = db.newRecord("item");               // a record that was not fetched
        rec.set("id", 2);
        rec.delete();
        assertEquals(List.of("deleted item 1", "deleted item 2"), heard.events);
        assertEquals(0, count());
    }

    @Test
    void aRollbackIsHeardOnce() throws Exception {
        db.fetchOne("select * from item where id = 1").delete();
        db.rollback();
        assertEquals(List.of("deleted item 1", "rolled back"), heard.events);
        assertEquals(2, count());
    }

    @Test
    void aListenerIsAddedOnceAndCanBeRemoved() throws Exception {
        db.addListener(heard);
        db.addListener(null);
        Recorder second = new Recorder();
        db.addListener(second);
        db.rollback();
        assertEquals(1, heard.events.size());
        assertEquals(1, second.events.size());

        db.removeListener(heard);
        db.removeListener(heard);
        db.rollback();
        assertEquals(1, heard.events.size());
        assertEquals(2, second.events.size());

        db.removeListener(second);
        assertNull(db.listeners);                        // back to the no-listener state
        db.rollback();
        assertEquals(2, second.events.size());
    }

    @Test
    void aListenerMayRemoveItselfWhileItIsCalled() throws Exception {
        db.removeListener(heard);
        final int[] calls = {0};
        ConnectionListener once = new ConnectionListener() {
            @Override
            public void rolledBack(Connection conn) {
                calls[0]++;
                conn.removeListener(this);
            }
        };
        db.addListener(once);
        db.rollback();
        db.rollback();
        assertEquals(1, calls[0]);
    }

    @Test
    void aListenersExceptionReachesTheCallerAfterTheDatabaseChanged() throws Exception {
        db.addListener(new ConnectionListener() {
            @Override
            public void recordUpdated(Record rec, List<String> changedColumns) {
                throw new IllegalStateException("from the listener");
            }
        });
        Record rec = db.fetchOne("select * from item where id = ?", 1);
        rec.set("qty", 99);
        assertEquals("from the listener", assertThrows(IllegalStateException.class, rec::update).getMessage());
        assertEquals(99, db.fetchOne("select qty from item where id = 1").getInt("qty"));
    }

    @Test
    void withNoListenerEverythingWorksAsBefore() throws Exception {
        db.removeListener(heard);
        Record rec = db.fetchOne("select * from item where id = ?", 1);
        rec.set("qty", 5);
        rec.update();
        db.fetchOne("select * from item where id = ?", 2).delete();
        assertEquals(1, count());
        db.rollback();
        assertEquals(2, count());
        assertEquals(List.of(), heard.events);
    }
}
