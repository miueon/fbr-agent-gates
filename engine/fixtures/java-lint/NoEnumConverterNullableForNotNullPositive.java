public class NoEnumConverterNullableForNotNullPositive {
    Target convert(Request request) {
        return EnumConverter.valueOfNullable(request.value, Target.class);
    }
}

class Request {
    @NotNull
    Source value;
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

@interface NotNull {
}
