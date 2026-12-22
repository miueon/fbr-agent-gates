import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;

public interface WebserviceMethodRequiresPathNegativeWebService {
    @GET
    @Path("/test")
    void get();
}
