package app.probe.r4positive;

import core.framework.mongo.MongoEnumValue;

public enum R4UnownedStatus {
    @MongoEnumValue("active")
    ACTIVE,
    @MongoEnumValue("closed")
    CLOSED
}
