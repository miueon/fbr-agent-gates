public class NoEnumConverterNullableForNotNullNestedPositive {
    // nested @NotNull message field through the direct 2-arg overload
    static Target directNested(CrawlResultMessage message) {
        return EnumConverter.valueOfNullable(message.keywordResult.priority, Target.class);
    }

    // top-level contract field through the 3-arg default overload
    static Target defaultOverload(CrawlResultMessage message) {
        return EnumConverter.valueOfNullable(message.priority, Target.class, Target.P0);
    }

    // local alias of a nested @NotNull field
    static Target aliased(CrawlResultMessage message) {
        var priority = message.keywordResult.priority;
        return EnumConverter.valueOfNullable(priority, Target.class);
    }

    // public static helper whose complete caller set supplies trusted origins
    static Target viaHelper(CrawlResultMessage message) {
        return toTarget(message.keywordResult.priority);
    }

    private static Target toTarget(CrawlResultMessage.Priority priority) {
        return EnumConverter.valueOfNullable(priority, Target.class);
    }
}

class CrawlResultMessage {
    @NotNull
    public Priority priority;

    @NotNull
    public KeywordResult keywordResult = new KeywordResult();

    public enum Priority {
        P0,
        P1
    }

    public static class KeywordResult {
        @NotNull
        public Priority priority = Priority.P0;
    }
}

enum Target {
    P0,
    P1
}

class EnumConverter {
    static <A extends Enum<A>, B extends Enum<B>> B valueOfNullable(A value, Class<B> targetClass) {
        return null;
    }

    static <A extends Enum<A>, B extends Enum<B>> B valueOfNullable(A value, Class<B> targetClass, B fallback) {
        return null;
    }
}

@interface NotNull {
}
