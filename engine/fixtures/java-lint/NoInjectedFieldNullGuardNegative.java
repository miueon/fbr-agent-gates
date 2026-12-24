import core.framework.inject.Inject;
import java.util.Optional;

public class NoInjectedFieldNullGuardNegative {
    @Inject
    CatalogRepository catalogRepository;
    @Inject
    @Nullable
    PricingService pricingService;
    @Inject
    Optional<CatalogRepository> optionalRepository;
    @Inject
    StockService stockService;

    String resolve(String id, PricingService external) {
        String guarded = guard(id, external);
        return catalogRepository.find(id) + guarded + stockService.count();
    }

    private String guard(String id, PricingService external) {
        if (id == null) {
            return "missing";
        }
        if (external == null) {
            return "missing";
        }
        if (this.pricingService == null) {
            return "unavailable";
        }
        if (optionalRepository == null) {
            return "unavailable";
        }
        return "ok";
    }
}
