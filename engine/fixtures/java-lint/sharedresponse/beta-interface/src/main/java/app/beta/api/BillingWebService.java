package app.beta.api;

import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

import app.shared.SharedResponse;

@Path("/billing")
public interface BillingWebService {

    @GET
    @Path("/:id")
    TrackingResponse get(@PathParam("id") String id);

    @GET
    @Path("/shared")
    SharedResponse shared();
}
