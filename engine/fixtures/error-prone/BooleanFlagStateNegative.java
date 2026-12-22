import java.util.List;

public class BooleanFlagStateNegative {
    String render(List<String> values) {
        return values.stream().anyMatch(value -> value.startsWith("vip")) ? "VIP" : "STANDARD";
    }
}
