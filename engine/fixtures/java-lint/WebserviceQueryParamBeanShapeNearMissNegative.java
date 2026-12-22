import core.framework.api.web.service.POST;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.Property;
import java.util.List;

public interface WebserviceQueryParamBeanShapeNearMissNegativeWebService {
    @POST
    @Path("/test")
    void search(SearchTestRequest request);
}

class SearchTestRequest {
    @Property(name = "ids")
    public List<String> ids;
}
