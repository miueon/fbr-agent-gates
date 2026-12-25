package app.probe.r4serviceonly;

import core.framework.mongo.MongoEnumValue;

public enum R4ServiceOnlyStatus {
    @MongoEnumValue("active")
    ACTIVE,
    @MongoEnumValue("closed")
    CLOSED
}
