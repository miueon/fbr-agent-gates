import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;

public interface DtoPluralListByPositiveWebService {
    @GET
    @Path("/product/list")
    ProductResponse listProductsByIds();
}

class ProductResponse {
}
