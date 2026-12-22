import core.framework.api.json.Property;

public class DuplicateNestedTypeMirrorApiNegative {
    public enum FulfillmentView {
        @Property(name = "DELIVERY")
        DELIVERY,
        @Property(name = "PICKUP")
        PICKUP,
        @Property(name = "DINE_IN")
        DINE_IN
    }
}
