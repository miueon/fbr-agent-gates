import core.framework.api.web.service.Property;

public class DtoNoDuplicatePropertyNameNearMissNegativeResponse {
    @Property(name = "name")
    public String name;

    public static class Inner {
        @Property(name = "name")
        public String name;
    }
}
