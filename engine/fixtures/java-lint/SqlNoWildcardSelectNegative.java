import java.util.List;

public class SqlNoWildcardSelectNegative {
    private final Database database = new Database();

    void load() {
        database.select("SELECT id, email FROM users WHERE id = ?", User.class, "user-1");
    }
}

class Database {
    <T> List<T> select(String sql, Class<T> viewClass, Object... params) {
        return List.of();
    }
}

class User {
}
