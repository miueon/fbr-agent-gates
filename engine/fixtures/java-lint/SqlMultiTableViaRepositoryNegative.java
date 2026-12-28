public class SqlMultiTableViaRepositoryNegative {
    private final Database database = new Database();
    private final OrderRepository orderRepository = new OrderRepository();

    void loadJoin() {
        database.select("SELECT o.order_id FROM orders o JOIN users u ON o.user_id = u.user_id WHERE o.user_id = ?", OrderSummaryView.class, 1);
    }

    void loadSingle() {
        orderRepository.select("SELECT order_id FROM orders WHERE user_id = ?", 1);
    }
}

class OrderSummaryView {
    public long orderId;
}

class Database {
    java.util.List select(String sql, Class viewClass, Object... params) {
        return java.util.List.of();
    }
}

class OrderRepository {
    java.util.List select(String where, Object... params) {
        return java.util.List.of();
    }
}
