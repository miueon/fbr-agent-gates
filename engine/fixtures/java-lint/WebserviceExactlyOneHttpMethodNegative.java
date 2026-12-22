import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;

public interface WebserviceExactlyOneHttpMethodNegativeWebService {
    @GET
    @Path("/test")
    void get();
}
