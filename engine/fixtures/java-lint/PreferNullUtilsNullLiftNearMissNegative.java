import java.util.Optional;

public class PreferNullUtilsNullLiftNearMissNegative {
    String city(Address address) {
        return Optional.ofNullable(address).map(it -> it.city).map(String::trim).orElse(null);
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
