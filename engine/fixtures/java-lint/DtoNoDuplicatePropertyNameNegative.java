import core.framework.api.web.service.Property;

public class DtoNoDuplicatePropertyNameNegativeResponse {
    @Property(name = "name")
    public String name;

    @Property(name = "display_name")
    public String displayName;
}
