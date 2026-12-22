import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.QueryParam;

public interface WebserviceQueryParamBeanShapeNegativeWebService {
    @GET
    @Path("/test")
    void search(SearchTestRequest request);
}

class SearchTestRequest {
    @QueryParam(name = "q")
    public String q;
}
