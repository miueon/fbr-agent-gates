import core.framework.inject.Inject;

public class ThinServiceRelayPositiveService {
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
