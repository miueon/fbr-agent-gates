import core.framework.api.web.service.DELETE;
import core.framework.api.web.service.POST;
import core.framework.api.web.service.PUT;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface WebserviceVerbHttpMethodMatchPositiveWebService {
    @PUT
    @Path("/bo/role")
    void create(BOCreateRoleRequest request);

    @POST
    @Path("/bo/role/:id")
    void delete(@PathParam("id") String roleId);

    @POST
    @Path("/ajax/order/:id")
    void update(@PathParam("id") String orderId, UpdateOrderAJAXRequest request);

    @POST
    @Path("/ajax/order/:id")
    void get(@PathParam("id") String orderId);

    @DELETE
    @Path("/ajax/order")
    void upsert(UpsertOrderRequest request);
}

class BOCreateRoleRequest {
}

class UpdateOrderAJAXRequest {
}

class UpsertOrderRequest {
}
