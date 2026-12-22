public class SqlPreferDBStringUtilTableNameNegative {
    String sql() {
        return Strings.format("SELECT id FROM {} WHERE id = ?", DBStringUtil.tableName(User.class));
    }
}

class Strings {
    static String format(String template, Object... args) {
        return template.replace("{}", String.valueOf(args[0]));
    }
}

class DBStringUtil {
    static <T> String tableName(Class<T> entityClass) {
        return entityClass.getSimpleName().toLowerCase();
    }
}

@interface Table {
}

@Table
class User {
}
