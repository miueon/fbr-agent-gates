public class EnumGetValuePositive {
}

enum ProbeChannel {
    EMAIL,
    SMS;

    public String getValue() {
        return name();
    }

    public String getCode() {
        return this.name();
    }

    public String getLabel() {
        return "channel:" + name();
    }
}
