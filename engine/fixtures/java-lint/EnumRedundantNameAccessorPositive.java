public class EnumRedundantNameAccessorPositive {
}

enum NotifyChannel {
    EMAIL,
    SMS;

    public String value() {
        return name();
    }

    public String code() {
        return this.name();
    }
}
