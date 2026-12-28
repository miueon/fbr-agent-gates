public class UpsertAutoIncrementNegative {
    private final OrderRepository orderRepository = new OrderRepository();
    private final CustomerService customerService = new CustomerService();

    void save(PlainOrder057 order) {
        orderRepository.upsert(order);
        customerService.upsert(order);
    }
}

class OrderRepository {
    boolean upsert(PlainOrder057 order) {
        return true;
    }
}

class CustomerService {
    boolean upsert(PlainOrder057 order) {
        return true;
    }
}
