package app.alpha.api;

import core.framework.api.web.service.GET;
import core.framework.api.web.service.POST;
import core.framework.api.web.service.Path;

import app.shared.SharedResponse;

@Path("/misc")
public interface MiscWebService {

    @POST
    @Path("/void")
    void ping();

    @GET
    @Path("/ext")
    String external();

    @GET
    @Path("/own")
    MiscResponse own();

    @GET
    @Path("/shared")
    SharedResponse shared();

    @GET
    @Path("/helper")
    default MiscResponse helper() {
        throw new UnsupportedOperationException();
    }
}
