import java.util.Collection;
import java.util.List;
import java.util.stream.Collectors;

public class SqlPreferDBStringUtilPlaceholderTextNegative {
    private final Database database = new Database();

    void deleteUsers(List<String> userIds) {
        database.execute(Strings.format("DELETE FROM users WHERE id IN ({})", DBStringUtil.placeHolderText(userIds)), userIds.toArray());
    }
}

class Database {
    int execute(String sql, Object... params) {
        return 1;
    }
}

class Strings {
    static String format(String template, Object... args) {
        return template.replace("{}", String.valueOf(args[0]));
    }
}

class DBStringUtil {
    static <T> String placeHolderText(Collection<T> values) {
        return values.stream().map(value -> "?").collect(Collectors.joining(","));
    }
}
