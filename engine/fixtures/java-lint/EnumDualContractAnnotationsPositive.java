public class EnumDualContractAnnotationsPositive {
}

enum OrderStatus {
    @DBEnumValue("PENDING")
    @Property(name = "PENDING")
    PENDING,
    @DBEnumValue("PAID")
    @Property(name = "PAID")
    PAID
}

@interface DBEnumValue {
    String value();
}

@interface Property {
    String name();
}
