public class SqlNoSingleQuoteSqlPositive {
    private final Database database = new Database();

    int count() {
        var builder = new StringBuilder(128);
        builder.append("SELECT COUNT(1) FROM reviews WHERE status = 'PUBLISHED'");
        return database.selectOne(builder.toString(), Integer.class).orElse(0);
    }
}

class Database {
    <T> java.util.Optional<T> selectOne(String sql, Class<T> viewClass, Object... params) {
        return java.util.Optional.empty();
    }
}
