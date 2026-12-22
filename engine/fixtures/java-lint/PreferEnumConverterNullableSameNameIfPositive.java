public class PreferEnumConverterNullableSameNameIfPositive {
    void convert(Source value, Response response) {
        if (value != null) {
            response.target = Target.valueOf(value.name());
        }
    }
}

class Response {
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
