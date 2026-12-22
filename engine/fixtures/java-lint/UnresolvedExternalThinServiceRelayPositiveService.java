import core.framework.inject.Inject;
import missing.external.TypeOnlyUsedForImports;

public class UnresolvedExternalThinServiceRelayPositiveService {
    @Inject
    DownstreamService downstreamService;

    public String relay(String id) {
        return downstreamService.fetch(id);
    }
}

class DownstreamService {
    String fetch(String id) {
        return id;
    }
}
