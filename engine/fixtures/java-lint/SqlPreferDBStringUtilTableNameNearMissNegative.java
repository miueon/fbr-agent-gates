public class SqlPreferDBStringUtilTableNameNearMissNegative {
    String tableName() {
        return User.class.getAnnotation(Table.class).name();
    }
}

@interface Table {
    String name() default "users";
}

@Table
class User {
}
