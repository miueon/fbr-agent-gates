import core.framework.inject.Inject;

public class NoInjectedFieldNullGuardPositive {
    @Inject
    CatalogRepository catalogRepository;
    @Inject
    PricingService pricingService;

    String lookup(String id) {
        if (catalogRepository == null) {
            return "unavailable";
        }
        return this.pricingService != null ? catalogRepository.find(id) : "unavailable";
    }
}
