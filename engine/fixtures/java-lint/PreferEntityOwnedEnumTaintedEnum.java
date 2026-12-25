import core.framework.mongo.MongoEnumValue;

public enum R4TaintedStatus {
    @MongoEnumValue("active")
    ACTIVE,
    @MongoEnumValue("closed")
    CLOSED
}
