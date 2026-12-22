import java.util.List;

public class BooleanFlagStatePositive {
    String render(List<String> values) {
        boolean found = false;
        for (String value : values) {
            if (value.startsWith("vip")) {
                found = true;
            }
        }
        return found ? "VIP" : "STANDARD";
    }
}
