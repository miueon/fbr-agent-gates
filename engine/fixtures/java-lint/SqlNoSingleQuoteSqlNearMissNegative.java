public class SqlNoSingleQuoteSqlNearMissNegative {
    private final Database database = new Database();

    void run() {
        var message = "it's only display text";
        database.execute("DELETE FROM reviews WHERE id = ?", "review-1");
        message.length();
    }
}

class Database {
    int execute(String sql, Object... params) {
        return 1;
    }
}
