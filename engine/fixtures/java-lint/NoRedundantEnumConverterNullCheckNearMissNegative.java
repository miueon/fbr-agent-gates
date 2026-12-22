public class NoRedundantEnumConverterNullCheckNearMissNegative {
    void convert(Source value, Response response) {
        if (value != null) {
            response.hasValue = true;
            response.target = EnumConverter.valueOfNullable(value, Target.class);
        }
    }
}

class Response {
    boolean hasValue;
    Target target;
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
