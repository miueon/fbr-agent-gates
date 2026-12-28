public class EnumRedundantNameAccessorNegative {
}

interface CodedEnum {
    String code();
}

enum StoredChannel implements CodedEnum {
    EMAIL("email"),
    SMS("sms");

    private final String wire;

    StoredChannel(String wire) {
        this.wire = wire;
    }

    public String value() {
        return wire;
    }

    @Override
    public String code() {
        return name();
    }
}
