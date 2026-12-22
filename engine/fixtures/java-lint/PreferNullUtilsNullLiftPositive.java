import java.util.Optional;

public class PreferNullUtilsNullLiftPositive {
    String city(Address address) {
        return Optional.ofNullable(address).map(it -> it.city).orElse(null);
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
