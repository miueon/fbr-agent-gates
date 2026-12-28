public class UpsertAutoIncrementPositive {
    private final OrderRepository orderRepository = new OrderRepository();

    void save(AutoIncrementOrder057 order) {
        orderRepository.upsert(order);
    }
}

class OrderRepository {
    boolean upsert(AutoIncrementOrder057 order) {
        return true;
    }
}
