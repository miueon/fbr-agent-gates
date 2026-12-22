import java.util.List;
import java.util.stream.Collectors;

public class SqlPreferDBStringUtilPlaceholderTextNearMissNegative {
    String label(List<String> userIds) {
        var placeholders = userIds.stream().map(id -> "?").collect(Collectors.joining(","));
        return Strings.format("joined placeholders: {}", placeholders);
    }
}

class Strings {
    static String format(String template, Object... args) {
        return template.replace("{}", String.valueOf(args[0]));
    }
}
