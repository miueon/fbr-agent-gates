import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface WebservicePathParamMatchNegativeWebService {
    @GET
    @Path("/test/:id")
    void get(@PathParam("id") String id);
}
