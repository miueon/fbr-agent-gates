import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;

public interface PluralPathResourcePositiveWebService {
    @GET
    @Path("/ajax/roles")
    RolesAJAXResponse getRoles();
}

class RolesAJAXResponse {
}
