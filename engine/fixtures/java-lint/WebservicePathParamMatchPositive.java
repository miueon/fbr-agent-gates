import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface WebservicePathParamMatchPositiveWebService {
    @GET
    @Path("/test/:id/:location_id")
    void get(@PathParam("id") String id, @PathParam("extra") String extra);
}
