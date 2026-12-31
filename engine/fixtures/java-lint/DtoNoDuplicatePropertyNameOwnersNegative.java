import core.framework.api.web.service.Property;

public class DtoNoDuplicatePropertyNameOwnersNegativeResponse {
    public static class Buyer {
        public static class Address {
            @Property(name = "city")
            public String city;
        }
    }

    public static class Seller {
        public static class Address {
            @Property(name = "city")
            public String city;
        }
    }
}
