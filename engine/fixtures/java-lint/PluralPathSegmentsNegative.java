import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

public interface PluralPathSegmentsNegativeWebService {
    @GET
    @Path("/media/:id")
    MediaResponse getMedia(@PathParam("id") String id);

    @GET
    @Path("/user/:id/order")
    OrderResponse getOrder(@PathParam("id") String id);

    @GET
    @Path("/product/by-ids")
    ProductResponse listByIds();

    @GET
    @Path("/product/list")
    MediaResponse listMedia();
}

class MediaResponse {
}

class OrderResponse {
}

class ProductResponse {
}
