public class SqlNoSingleQuoteSqlJsonPathNegative {
    private final Database database = new Database();

    int count() {
        return database.selectOne("SELECT COUNT(1) FROM reviews WHERE JSON_EXTRACT(meta, '$.applied_by') = ?", Integer.class, "user-1").orElse(0);
    }
}

class Database {
    java.util.Optional selectOne(String sql, Class viewClass, Object... params) {
        return java.util.Optional.empty();
    }
}
