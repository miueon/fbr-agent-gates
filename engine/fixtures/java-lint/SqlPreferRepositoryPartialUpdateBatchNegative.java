import java.util.List;

public class SqlPreferRepositoryPartialUpdateBatchNegative {
    private final Database database = new Database();

    void overrideBalances(List<Object[]> params) {
        database.batchExecute("UPDATE loyalty_accounts SET balance_points = ?, lifetime_points = ? WHERE id = ?", params);
    }
}

class Database {
    int batchExecute(String sql, List<Object[]> params) {
        return 1;
    }
}
