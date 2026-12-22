public class NoRedundantEnumConverterNullCheckTernaryDefaultPositive {
    Target convert(Source value) {
        return value == null ? Target.ACTIVE : EnumConverter.valueOfNullable(value, Target.class);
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
