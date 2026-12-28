public class NoServiceRepositoryReachThroughPositive {
    private final MerchantService merchantService = new MerchantService();
    private final OrderService orderService = new OrderService();

    void sync() {
        merchantService.getMerchantCollection().replace(new Object());
        orderService.orderRepository.insert(new Object());
    }
}

class MerchantService {
    ReachDemoCollection getMerchantCollection() {
        return new ReachDemoCollection();
    }
}

class OrderService {
    final ReachDemoRepository orderRepository = new ReachDemoRepository();
}

class ReachDemoCollection {
    void replace(Object row) {
    }
}

class ReachDemoRepository {
    void insert(Object row) {
    }
}
