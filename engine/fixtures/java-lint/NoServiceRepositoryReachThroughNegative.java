public class NoServiceRepositoryReachThroughNegative {
    private final MerchantService merchantService = new MerchantService();
    private final ReachDemoRepository demoRepository = new ReachDemoRepository();

    Object load(long id) {
        demoRepository.insert(new Object());
        return merchantService.getMerchantById(id);
    }
}

class MerchantService {
    Object getMerchantById(long id) {
        return null;
    }
}

class ReachDemoRepository {
    void insert(Object row) {
    }
}
