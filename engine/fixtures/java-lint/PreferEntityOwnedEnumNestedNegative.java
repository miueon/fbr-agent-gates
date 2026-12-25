import core.framework.mongo.MongoEnumValue;

public class PreferEntityOwnedEnumNestedNegative {
    public enum NestedStatus {
        @MongoEnumValue("active")
        ACTIVE
    }
}
