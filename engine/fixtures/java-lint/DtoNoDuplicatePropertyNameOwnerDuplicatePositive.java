import core.framework.api.web.service.Property;

public class DtoNoDuplicatePropertyNameOwnerDuplicatePositiveResponse {
    public static class Buyer {
        public static class Address {
            @Property(name = "city")
            public String city;

            @Property(name = "city")
            public String cityName;
        }
    }

    public static class Seller {
        public static class Address {
            @Property(name = "city")
            public String city;
        }
    }
}
