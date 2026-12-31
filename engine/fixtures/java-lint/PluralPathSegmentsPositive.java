import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface PluralPathSegmentsPositiveWebService {
    @GET
    @Path("/users/:id")
    UserResponse getUser(@PathParam("id") String id);

    @GET
    @Path("/user/orders")
    OrderResponse ordersForUser();

    @GET
    @Path("/api/v1/orders")
    OrderResponse apiOrders();
}

class UserResponse {
}

class OrderResponse {
}
