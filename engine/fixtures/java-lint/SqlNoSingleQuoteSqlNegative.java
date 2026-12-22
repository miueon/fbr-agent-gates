public class SqlNoSingleQuoteSqlNegative {
    private final Database database = new Database();

    int count() {
        return database.selectOne("SELECT COUNT(1) FROM reviews WHERE status = ?", Integer.class, "PUBLISHED").orElse(0);
    }
}

class Database {
    <T> java.util.Optional<T> selectOne(String sql, Class<T> viewClass, Object... params) {
        return java.util.Optional.empty();
    }
}
