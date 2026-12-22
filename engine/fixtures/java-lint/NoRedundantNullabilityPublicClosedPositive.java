public class NoRedundantNullabilityPublicClosedPositive {
    // positive 7: public static helper whose complete production caller set supplies trusted @NotNull origins
    public static String provenanceClosedConvert(ClosedResultMessage message) {
        return provenanceClosedHelper(message.executionStatus);
    }

    public static String provenanceClosedHelper(ClosedResultMessage.ExecutionStatus status) {
        return status == null ? "missing" : status.name();
    }
}

class ClosedResultMessage {
    @NotNull
    public ExecutionStatus executionStatus;

    public enum ExecutionStatus {
        SUCCESS,
        FAILED
    }
}

@interface NotNull {
}
