import core.framework.api.web.service.POST;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface WebserviceSingleRequestBeanNegativeWebService {
    @POST
    @Path("/test/:id")
    void update(@PathParam("id") String id, UpdateRequest request);
}

class UpdateRequest {
}
