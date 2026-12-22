import core.framework.api.web.service.POST;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface WebserviceSingleRequestBeanPositiveWebService {
    @POST
    @Path("/test/:id")
    void update(@PathParam("id") String id, FirstRequest first, SecondRequest second);
}

class FirstRequest {
}

class SecondRequest {
}
