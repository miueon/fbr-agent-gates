public class PreferEnumConverterNullableSameNamePositive {
    Target convert(Source value) {
        return value == null ? null : Target.valueOf(value.name());
    }
}

enum Source {
    ACTIVE
}

enum Target {
    ACTIVE
}

class EnumConverter {
    static <A extends Enum<A>, B extends Enum<B>> B valueOfNullable(A value, Class<B> targetClass) {
        return null;
    }
}
