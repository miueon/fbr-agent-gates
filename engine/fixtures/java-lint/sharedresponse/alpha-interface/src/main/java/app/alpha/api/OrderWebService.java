package app.alpha.api;

import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

@Path("/order")
public interface OrderWebService {

    @GET
    @Path("/:id")
    OrderResponse get(@PathParam("id") String id);

    @GET
    @Path("/list")
    OrderResponse list();
}
