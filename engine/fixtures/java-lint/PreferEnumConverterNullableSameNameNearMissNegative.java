public class PreferEnumConverterNullableSameNameNearMissNegative {
    Target convert(Source value) {
        return Target.valueOf(value.name());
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
