public class NoRedundantNullabilityPublicOpenNegative {
    // negative 3: a public static helper with an unverifiable same-name candidate caller stays NotProven
    public static String provenanceOpenConvert(OpenResultMessage message) {
        return provenanceOpenHelper(message.executionStatus);
    }

    public static String provenanceOpenHelper(OpenResultMessage.ExecutionStatus status) {
        return status == null ? "missing" : status.name();
    }
}

class OpenResultMessage {
    @NotNull
    public ExecutionStatus executionStatus;

    public enum ExecutionStatus {
        SUCCESS,
        FAILED
    }
}

@interface NotNull {
}
