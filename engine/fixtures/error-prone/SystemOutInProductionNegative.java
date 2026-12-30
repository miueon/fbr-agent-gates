import java.util.List;

public class SystemOutInProductionNegative {
    int length(List<String> values) {
        return values.size();
    }

    String render(String message) {
        return "[" + message + "]";
    }

    boolean isAlert(String message) {
        return message.startsWith("ALERT");
    }
}
