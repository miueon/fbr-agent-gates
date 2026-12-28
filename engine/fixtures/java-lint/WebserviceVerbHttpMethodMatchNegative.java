import core.framework.api.web.service.DELETE;
import core.framework.api.web.service.GET;
import core.framework.api.web.service.PATCH;
import core.framework.api.web.service.POST;
import core.framework.api.web.service.PUT;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface WebserviceVerbHttpMethodMatchNegativeWebService {
    @POST
    @Path("/bo/role")
    void create(BOCreateRoleRequest request);

    @GET
    @Path("/ajax/order/:id")
    GetOrderAJAXResponse get(@PathParam("id") String orderId);

    @PUT
    @Path("/ajax/order/:id")
    void update(@PathParam("id") String orderId, UpdateOrderAJAXRequest request);

    @PATCH
    @Path("/ajax/order/:id/billing")
    void updateBilling(@PathParam("id") String orderId, UpdateBillingRequest request);

    @PUT
    @Path("/ajax/order")
    void upsert(UpsertOrderRequest request);

    @DELETE
    @Path("/ajax/order/:id")
    void delete(@PathParam("id") String orderId);

    @POST
    @Path("/ajax/token")
    ConnectionTokenResponse getConnectionToken(GetConnectionTokenRequest request);

    @POST
    @Path("/ajax/order/search")
    SearchOrderAJAXResponse search(SearchOrderAJAXRequest request);

    @POST
    @Path("/ajax/order/check")
    void check(CheckOrderRequest request);
}

class BOCreateRoleRequest {
}

class GetOrderAJAXResponse {
}

class UpdateOrderAJAXRequest {
}

class UpdateBillingRequest {
}

class UpsertOrderRequest {
}

class ConnectionTokenResponse {
}

class GetConnectionTokenRequest {
}

class SearchOrderAJAXResponse {
}

class SearchOrderAJAXRequest {
}

class CheckOrderRequest {
}
