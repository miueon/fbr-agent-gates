import core.framework.api.web.service.DELETE;
import core.framework.api.web.service.GET;
import core.framework.api.web.service.POST;
import core.framework.api.web.service.PUT;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface WebserviceVerbHttpMethodMatchNegativeWebService {
    @GET
    @Path("/ajax/order/:id")
    GetOrderAJAXResponse get(@PathParam("id") String orderId);

    @GET
    @Path("/ajax/order")
    ListOrderAJAXResponse list();

    @PUT
    @Path("/ajax/order/list")
    ListOrderAJAXResponse list(ListOrderAJAXRequest request);

    @POST
    @Path("/bo/role")
    void create(BOCreateRoleRequest request);

    @PUT
    @Path("/ajax/order/:id")
    void update(@PathParam("id") String orderId, UpdateOrderAJAXRequest request);

    @POST
    @Path("/ajax/order/:id")
    void delete(@PathParam("id") String orderId);

    @DELETE
    @Path("/ajax/order/:id")
    void delete(@PathParam("id") String orderId, DeleteOrderRequest request);

    @PUT
    @Path("/ajax/order")
    void delete(DeleteOrdersRequest request);

    @PUT
    @Path("/ajax/order/search")
    SearchOrderAJAXResponse search(SearchOrderAJAXRequest request);

    @PUT
    @Path("/ajax/order")
    void upsert(UpsertOrderRequest request);

    @POST
    @Path("/ajax/order/check")
    void check(CheckOrderRequest request);
}

class GetOrderAJAXResponse {
}

class ListOrderAJAXResponse {
}

class ListOrderAJAXRequest {
}

class BOCreateRoleRequest {
}

class UpdateOrderAJAXRequest {
}

class DeleteOrderRequest {
}

class DeleteOrdersRequest {
}

class SearchOrderAJAXResponse {
}

class SearchOrderAJAXRequest {
}

class UpsertOrderRequest {
}

class CheckOrderRequest {
}
