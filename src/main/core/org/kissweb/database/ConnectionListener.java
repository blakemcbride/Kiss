package org.kissweb.database;

import java.util.List;

/**
 * Receives notice of what happens through a {@link Connection}: a {@link Record} updated or
 * deleted, and a rollback.  A listener is registered with {@link Connection#addListener} and is
 * called on the thread that uses the connection, after the database operation has succeeded.
 * <br><br>
 * Every method has an empty default, so a listener implements only what it needs.  With no
 * listener registered, which is the normal case, the cost is one null check per operation.
 * <br><br>
 * An exception a listener throws reaches the caller of the operation.  The database operation
 * has been carried out by then, but not committed.
 *
 * @see Connection#addListener(ConnectionListener)
 * @see Connection#removeListener(ConnectionListener)
 */
public interface ConnectionListener {

    /**
     * Called after {@link Record#update()} has changed the row in the database.  It is not called
     * when the update found nothing to change.
     *
     * @param rec the record, holding its new values
     * @param changedColumns the names (lower case) of the columns whose values changed
     */
    default void recordUpdated(Record rec, List<String> changedColumns) {
    }

    /**
     * Called after {@link Record#delete()} has deleted the row from the database.
     *
     * @param rec the record that was deleted
     */
    default void recordDeleted(Record rec) {
    }

    /**
     * Called after {@link Connection#rollback()}.
     *
     * @param conn the connection that was rolled back
     */
    default void rolledBack(Connection conn) {
    }
}
