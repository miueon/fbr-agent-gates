public class WireEnumViewSuffixRequiredNegative {
    public static class NotifyRequest {
        public enum NotifyKind {
            @Property(name = "EMAIL")
            EMAIL,
            @Property(name = "SMS")
            SMS
        }
    }
}

enum NotifyTypeView {
    @Property(name = "EMAIL")
    EMAIL,
    @Property(name = "SMS")
    SMS
}

enum PersistedNotifyType {
    @DBEnumValue("EMAIL")
    EMAIL,
    @DBEnumValue("SMS")
    SMS
}

@interface Property {
    String name();
}

@interface DBEnumValue {
    String value();
}
