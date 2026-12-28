import core.framework.api.web.service.GET;
import core.framework.api.web.service.POST;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface PluralPathResourceNegativeWebService {
    @GET
    @Path("/ajax/order/list")
    ListOrderAJAXResponse listOrder();

    @GET
    @Path("/ajax/order/:id")
    GetOrderAJAXResponse get(@PathParam("id") String orderId);

    @POST
    @Path("/ajax/order/full-sync")
    void fullSync();

    @GET
    @Path("/bo/status/:id")
    GetStatusResponse getStatus(@PathParam("id") String statusId);
}

class ListOrderAJAXResponse {
}

class GetOrderAJAXResponse {
}

class GetStatusResponse {
}
