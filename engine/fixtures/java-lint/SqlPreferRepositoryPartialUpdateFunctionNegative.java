public class SqlPreferRepositoryPartialUpdateFunctionNegative {
    private final Database database = new Database();

    void touch(String id) {
        database.execute("UPDATE user_notice_logs SET updated_time = NOW() WHERE id = ?", id);
    }
}

class Database {
    int execute(String sql, Object... params) {
        return 1;
    }
}
