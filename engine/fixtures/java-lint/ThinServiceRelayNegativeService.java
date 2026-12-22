import core.framework.inject.Inject;

public class ThinServiceRelayNegativeService {
    @Inject
    DownstreamService downstreamService;

    public String relay(String id) {
        var normalizedId = id.trim();
        return downstreamService.fetch(normalizedId);
    }
}

class DownstreamService {
    String fetch(String id) {
        return id;
    }
}
