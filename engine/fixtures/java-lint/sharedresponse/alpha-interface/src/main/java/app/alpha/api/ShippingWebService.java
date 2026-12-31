package app.alpha.api;

import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

@Path("/shipping")
public interface ShippingWebService {

    @GET
    @Path("/:id")
    TrackingResponse track(@PathParam("id") String id);
}
