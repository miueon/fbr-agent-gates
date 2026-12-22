public class PreferNullUtilsNullLiftNegative {
    String city(Address address) {
        return NullUtils.orElseNull(address, it -> it.city);
    }
}

class Address {
    String city;
}

class NullUtils {
    static <T, R> R orElseNull(T value, java.util.function.Function<T, R> transformation) {
        return null;
    }
}
