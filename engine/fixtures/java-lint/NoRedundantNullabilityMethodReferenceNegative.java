import java.util.function.Function;

public class NoRedundantNullabilityMethodReferenceNegative {
    static String convert(ReferenceMessage message) {
        return describe(message.status);
    }

    static Function<String, String> escaped() {
        return NoRedundantNullabilityMethodReferenceNegative::describe;
    }

    private static String describe(String status) {
        return status == null ? "missing" : status;
    }
}

class ReferenceMessage {
    @NotNull
    public String status;
}

@interface NotNull {
}
