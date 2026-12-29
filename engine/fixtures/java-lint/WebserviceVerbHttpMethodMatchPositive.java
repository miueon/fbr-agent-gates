import core.framework.api.web.service.DELETE;
import core.framework.api.web.service.GET;
import core.framework.api.web.service.PATCH;
import core.framework.api.web.service.POST;
import core.framework.api.web.service.PUT;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface WebserviceVerbHttpMethodMatchPositiveWebService {
    @PUT
    @Path("/bo/role")
    void create(BOCreateRoleRequest request);

    @POST
    @Path("/ajax/order/:id")
    GetOrderAJAXResponse get(@PathParam("id") String orderId);

    @POST
    @Path("/ajax/token")
    ConnectionTokenResponse getConnectionToken(GetConnectionTokenRequest request);

    @POST
    @Path("/ajax/order/:id")
    void update(@PathParam("id") String orderId, UpdateOrderAJAXRequest request);

    @POST
    @Path("/ajax/order/search")
    SearchOrderAJAXResponse search(SearchOrderAJAXRequest request);

    @DELETE
    @Path("/ajax/order")
    void upsert(UpsertOrderRequest request);

    @POST
    @Path("/ajax/order/list")
    void list(ListOrderAJAXRequest request);

    @GET
    @Path("/ajax/order/:id")
    void delete(@PathParam("id") String orderId);

    @PATCH
    @Path("/ajax/order/:id/billing")
    void updateBilling(@PathParam("id") String orderId, UpdateBillingRequest request);
}

class BOCreateRoleRequest {
}

class GetOrderAJAXResponse {
}

class ConnectionTokenResponse {
}

class GetConnectionTokenRequest {
}

class UpdateOrderAJAXRequest {
}

class SearchOrderAJAXResponse {
}

class SearchOrderAJAXRequest {
}

class UpsertOrderRequest {
}

class ListOrderAJAXRequest {
}

class UpdateBillingRequest {
}
