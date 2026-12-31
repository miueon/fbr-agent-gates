package app.alpha.api;

import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

@Path("/invoice")
public interface InvoiceWebService {

    @GET
    @Path("/:id")
    InvoiceResponse get(@PathParam("id") String id);
}
