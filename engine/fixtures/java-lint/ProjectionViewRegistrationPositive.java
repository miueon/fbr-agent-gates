public class ProjectionViewRegistrationPositive {
    private final Database database = new Database();

    void load() {
        database.select("SELECT order_id FROM orders WHERE user_id = ?", UnregisteredProjectionView.class, 1);
    }
}

class Database {
    java.util.List select(String sql, Class viewClass, Object... params) {
        return java.util.List.of();
    }
}
