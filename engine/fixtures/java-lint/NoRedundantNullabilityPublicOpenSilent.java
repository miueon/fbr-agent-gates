public class NoRedundantNullabilityPublicClosedPositive {
    // renamed 043: public helper whose caller set is open so the defensive null check is sound and must stay silent
    public static String provenanceOpenConvert(ClosedResultMessage message) {
        return provenanceOpenHelper(message.executionStatus);
    }

    public static String provenanceOpenHelper(ClosedResultMessage.ExecutionStatus status) {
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
