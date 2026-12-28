public class EnumDualContractAnnotationsNegative {
    public enum PersistedStatus {
        @DBEnumValue("ACTIVE")
        ACTIVE,
        @DBEnumValue("INACTIVE")
        INACTIVE
    }

    public enum WireStatusView {
        @Property(name = "ACTIVE")
        ACTIVE,
        @Property(name = "INACTIVE")
        INACTIVE
    }
}

@interface DBEnumValue {
    String value();
}

@interface Property {
    String name();
}
