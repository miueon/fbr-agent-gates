public class SqlPreferRepositoryPartialUpdateBroadWhereNegative {
    private final Database database = new Database();

    void revokeByMerchant(String merchantId) {
        database.execute("UPDATE authorizations SET authorized_status = ? WHERE merchant_id = ?", "REVOKED", merchantId);
    }
}

class Database {
    int execute(String sql, Object... params) {
        return 1;
    }
}
