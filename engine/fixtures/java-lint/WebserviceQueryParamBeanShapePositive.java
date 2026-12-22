import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.Property;
import core.framework.api.web.service.QueryParam;
import java.util.List;

public interface WebserviceQueryParamBeanShapePositiveWebService {
    @GET
    @Path("/test")
    void search(SearchTestRequest request);
}

class SearchTestRequest {
    @Property(name = "q")
    public String q;

    @QueryParam(name = "ids")
    public List<String> ids;
}
