public class ValueTypeFactoryNegative {
    private final long cents;

    private ValueTypeFactoryNegative(long cents) {
        this.cents = cents;
    }

    public static ValueTypeFactoryNegative of(long cents) {
        return new ValueTypeFactoryNegative(cents);
    }

    public static ValueTypeFactoryNegative parseAmount(String text) {
        return new ValueTypeFactoryNegative(Long.parseLong(text));
    }

    public long cents() {
        return cents;
    }
}
