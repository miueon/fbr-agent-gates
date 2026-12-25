import core.framework.mongo.MongoEnumValue;

public enum R4MultiStatus {
    @MongoEnumValue("active")
    ACTIVE,
    @MongoEnumValue("closed")
    CLOSED
}
