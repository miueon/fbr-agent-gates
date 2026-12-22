import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;

public interface WebservicePathParamMatchNearMissNegativeWebService {
    @GET
    @Path("/test")
    void list();
}
