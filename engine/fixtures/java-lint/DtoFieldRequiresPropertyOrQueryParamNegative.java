import core.framework.api.web.service.Property;
import core.framework.api.web.service.QueryParam;

public class DtoFieldRequiresPropertyOrQueryParamNegativeRequest {
    @Property(name = "name")
    public String name;

    @QueryParam(name = "q")
    public String q;
}
