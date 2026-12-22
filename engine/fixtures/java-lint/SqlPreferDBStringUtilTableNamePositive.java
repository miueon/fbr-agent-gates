public class SqlPreferDBStringUtilTableNamePositive {
    String sql() {
        return Strings.format("SELECT id FROM {} WHERE id = ?", User.class.getAnnotation(Table.class).name());
    }
}

class Strings {
    static String format(String template, Object... args) {
        return template.replace("{}", String.valueOf(args[0]));
    }
}

@interface Table {
}

@Table
class User {
}
