package app.alpha.api;

import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;

@Path("/order")
public interface OrderClient {

    @GET
    @Path("/list")
    OrderResponse listViaClient();
}
