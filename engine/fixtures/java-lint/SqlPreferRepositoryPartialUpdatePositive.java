public class SqlPreferRepositoryPartialUpdatePositive {
    private final Database database = new Database();

    void updateStatus(String id, String status) {
        database.execute("UPDATE user_notice_logs SET status = ? WHERE id = ?", status, id);
    }
}

class Database {
    int execute(String sql, Object... params) {
        return 1;
    }
}
