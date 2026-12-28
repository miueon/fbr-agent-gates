public class CreateThingRequest {
    public static class LineItem {
        public String productId;
    }

    public enum Kind {
        PRIMARY,
        SECONDARY
    }
}

interface ThingContract {
    class LineItem {
        public String productId;
    }
}
