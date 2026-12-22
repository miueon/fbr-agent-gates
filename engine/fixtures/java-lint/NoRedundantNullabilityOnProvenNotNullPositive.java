public class NoRedundantNullabilityOnProvenNotNullPositive {
    // positive 1: direct @NotNull message field null compare (non-throw form)
    static String direct(CrawlResultMessage message) {
        if (message.executionStatus == null) return "missing";
        return message.executionStatus.name();
    }

    // positive 2: local alias of a @NotNull field
    static String aliased(CrawlResultMessage message) {
        var status = message.executionStatus;
        return status == null ? "missing" : status.name();
    }

    // positive 3: private helper parameter whose complete caller scope supplies trusted origins
    static String viaPrivateHelper(CrawlResultMessage message) {
        return privateHelper(message.executionStatus);
    }

    private static String privateHelper(CrawlResultMessage.ExecutionStatus status) {
        if (status == null) return "missing";
        return status.name();
    }

    // positive 4: nested @NotNull message field through a helper with a null default
    static CrawlResultMessage.Priority viaNestedHelper(CrawlResultMessage message) {
        return toPriority(message.keywordResult.priority);
    }

    private static CrawlResultMessage.Priority toPriority(CrawlResultMessage.Priority priority) {
        return priority == null ? CrawlResultMessage.Priority.P1 : priority;
    }

    // positive 5: Optional.ofNullable on a proven value
    static String optionalLift(CrawlResultMessage message) {
        return (String) Optional.ofNullable(message.executionStatus).orElse("missing");
    }

    // positive 6: Objects.requireNonNullElse on a proven value
    static String defaultFallback(CrawlResultMessage message) {
        return Objects.requireNonNullElse(message.executionStatus, CrawlResultMessage.ExecutionStatus.FAILED).name();
    }

    // positive 8: merge whose every reaching branch is proven non-null
    static String merged(boolean flag, CrawlResultMessage first, CrawlResultMessage second) {
        var status = flag ? first.executionStatus : second.executionStatus;
        return Objects.nonNull(status) ? status.name() : "missing";
    }
}

class CrawlResultMessage {
    @NotNull
    public ExecutionStatus executionStatus;

    @NotNull
    public KeywordResult keywordResult = new KeywordResult();

    public enum ExecutionStatus {
        SUCCESS,
        FAILED
    }

    public enum Priority {
        P0,
        P1
    }

    public static class KeywordResult {
        @NotNull
        public Priority priority = Priority.P1;
    }
}

@interface NotNull {
}

class Optional {
    static <T> Optional ofNullable(T value) {
        return new Optional();
    }

    Object orElse(Object other) {
        return other;
    }
}

class Objects {
    static <T> T requireNonNullElse(T value, T fallback) {
        return value;
    }

    static boolean nonNull(Object value) {
        return true;
    }
}
