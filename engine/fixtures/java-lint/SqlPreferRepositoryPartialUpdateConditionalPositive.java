public class SqlPreferRepositoryPartialUpdateConditionalPositive {
    private final Database database = new Database();

    boolean acquireLock(String id, Boolean isSyncing, String updatedTime) {
        return database.execute("""
            UPDATE accounts
            SET is_syncing = ?, updated_time = ?
            WHERE id = ?
            AND is_syncing = ?
            """, Boolean.TRUE, updatedTime, id, isSyncing) == 1;
    }
}

class Database {
    int execute(String sql, Object... params) {
        return 1;
    }
}
