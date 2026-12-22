public class SqlPreferRepositoryPartialUpdateArithmeticNegative {
    private final Database database = new Database();

    void incrementBalance(String id, int points) {
        database.execute("UPDATE loyalty_accounts SET balance_points = balance_points + ? WHERE id = ?", points, id);
    }
}

class Database {
    int execute(String sql, Object... params) {
        return 1;
    }
}
