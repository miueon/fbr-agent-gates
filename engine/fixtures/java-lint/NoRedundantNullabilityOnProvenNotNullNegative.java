public class NoRedundantNullabilityOnProvenNotNullNegative {
    // negative 1: genuinely nullable field (no @NotNull) keeps null handling valid
    static String nullableField(RawResultMessage message) {
        if (message.executionStatus == null) return "missing";
        return message.executionStatus.name();
    }

    // negative 2: helper with one proven caller and one nullable caller keeps helper-internal null handling valid
    static String provenCaller(ProvenResultMessage message) {
        return mixedHelper(message.executionStatus);
    }

    static String nullableCaller(RawResultMessage message) {
        return mixedHelper(message.executionStatus);
    }

    private static String mixedHelper(ProvenResultMessage.ExecutionStatus status) {
        if (status == null) return "missing";
        return status.name();
    }

    // negative 4: local later reassigned from an unknown/nullable source
    static String reassigned(ProvenResultMessage message) {
        var status = message.executionStatus;
        status = message.unknownStatus();
        return status == null ? "missing" : status.name();
    }

    // negative 5: merge where one branch is unknown
    static String mergedUnknownBranch(boolean flag, ProvenResultMessage message) {
        var status = flag ? message.executionStatus : message.unknownStatus();
        return status == null ? "missing" : status.name();
    }

    // negative 6: unresolved virtual/interface dispatch stays open
    static String viaInterface(StatusHandler handler, ProvenResultMessage message) {
        return handler.describe(message.executionStatus);
    }

    // negative 7: container element flow fails open
    static String containerElement(ProvenResultMessage message) {
        var status = message.statuses().getFirst();
        return status == null ? "missing" : status.name();
    }

    // negative 8: arbitrary transform without a proven summary
    static String transformed(ProvenResultMessage message) {
        var status = transform(message.executionStatus);
        return status == null ? "missing" : status.name();
    }

    private static ProvenResultMessage.ExecutionStatus transform(ProvenResultMessage.ExecutionStatus status) {
        return ProvenResultMessage.ExecutionStatus.valueOf(status.name());
    }

    // negative 9: null handling on an unrelated non-contract local
    static String unrelatedLocal() {
        String value = System.getProperty("missing");
        return value == null ? "missing" : value;
    }
}

class ProvenResultMessage {
    @NotNull
    public ExecutionStatus executionStatus;

    ExecutionStatus unknownStatus() {
        return null;
    }

    java.util.List<ExecutionStatus> statuses() {
        return java.util.List.of();
    }

    public enum ExecutionStatus {
        SUCCESS,
        FAILED
    }
}

class RawResultMessage {
    public ProvenResultMessage.ExecutionStatus executionStatus;
}

interface StatusHandler {
    String describe(ProvenResultMessage.ExecutionStatus status);
}

class LoggingStatusHandler implements StatusHandler {
    // negative 6 (sink): public instance override has an open polymorphic caller world
    public String describe(ProvenResultMessage.ExecutionStatus status) {
        return status == null ? "missing" : status.name();
    }
}

@interface NotNull {
}
