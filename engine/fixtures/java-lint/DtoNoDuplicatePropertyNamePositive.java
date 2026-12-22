import core.framework.api.web.service.Property;

public class DtoNoDuplicatePropertyNamePositiveResponse {
    @Property(name = "name")
    public String name;

    @Property(name = "name")
    public String displayName;
}
