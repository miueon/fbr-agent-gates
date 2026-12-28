import java.util.List;
import java.util.stream.Collectors;

public class SqlPreferDBStringUtilPlaceholderTextPositive {
    private final Database database = new Database();

    void deleteUsers(List<String> userIds) {
        var placeholders = userIds.stream().map(id -> "\"" + id + "\"").collect(Collectors.joining(","));
        database.execute(Strings.format("DELETE FROM users WHERE id IN ({})", placeholders), userIds.toArray());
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
