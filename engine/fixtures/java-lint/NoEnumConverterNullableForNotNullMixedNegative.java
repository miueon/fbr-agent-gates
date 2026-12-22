public class NoEnumConverterNullableForNotNullMixedNegative {
    // genuinely nullable source stays allowed through the nullable converter
    static Target nullableSource(RawResultMessage message) {
        return EnumConverter.valueOfNullable(message.priority, Target.class);
    }

    // alias reassigned from an unknown source is NotProven
    static Target reassignedAlias(CrawlResultMessage message) {
        var priority = message.priority;
        priority = message.unknownPriority();
        return EnumConverter.valueOfNullable(priority, Target.class);
    }

    // helper with a nullable caller keeps helper-internal nullable conversion valid
    static Target provenCaller(CrawlResultMessage message) {
        return toTarget(message.priority);
    }

    static Target nullableCaller(RawResultMessage message) {
        return toTarget(message.priority);
    }

    public static Target toTarget(CrawlResultMessage.Priority priority) {
        return EnumConverter.valueOfNullable(priority, Target.class);
    }
}

class CrawlResultMessage {
    @NotNull
    public Priority priority;

    Priority unknownPriority() {
        return null;
    }

    public enum Priority {
        P0,
        P1
    }
}

class RawResultMessage {
    public CrawlResultMessage.Priority priority;
}

enum Target {
    P0,
    P1
}

class EnumConverter {
    static <A extends Enum<A>, B extends Enum<B>> B valueOfNullable(A value, Class<B> targetClass) {
        return null;
    }
}

@interface NotNull {
}
