import core.framework.mongo.MongoEnumValue;

public enum R4OwnedStatus {
    @MongoEnumValue("active")
    ACTIVE,
    @MongoEnumValue("closed")
    CLOSED
}
