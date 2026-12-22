import core.framework.api.web.service.GET;
import core.framework.api.web.service.POST;
import core.framework.api.web.service.Path;

public interface WebserviceExactlyOneHttpMethodPositiveWebService {
    @GET
    @POST
    @Path("/test")
    void update();
}
