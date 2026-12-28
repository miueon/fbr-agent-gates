public class SqlMultiTableViaRepositoryPositive {
    private final OrderRepository orderRepository = new OrderRepository();

    void load() {
        orderRepository.select("SELECT o.order_id FROM orders o JOIN users u ON o.user_id = u.user_id WHERE o.user_id = ?", 1);
    }

    void loadOne() {
        orderRepository.selectOne("SELECT o.order_id FROM orders o JOIN users u ON o.user_id = u.user_id WHERE o.user_id = ?", 1);
    }
}

class OrderRepository {
    java.util.List select(String where, Object... params) {
        return java.util.List.of();
    }

    java.util.Optional selectOne(String where, Object... params) {
        return java.util.Optional.empty();
    }
}
