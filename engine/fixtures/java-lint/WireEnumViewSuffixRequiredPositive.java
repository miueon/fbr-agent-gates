public class WireEnumViewSuffixRequiredPositive {
}

enum NotifyType {
    @Property(name = "EMAIL")
    EMAIL,
    @Property(name = "SMS")
    SMS
}

@interface Property {
    String name();
}
