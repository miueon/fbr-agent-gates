import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.QueryParam;

public interface WebserviceSingleRequestBeanNearMissNegativeWebService {
    @GET
    @Path("/test")
    void get(@QueryParam(name = "id") String id, SearchRequest request);
}

class SearchRequest {
}
