public class AnnotationOwnedValidationNullMessagePositiveService {
    // broadened null-check slice: direct @NotNull Message field with if-throw
    void directMessageField(CrawlResultMessage message) {
        if (message.executionStatus == null) throw new IllegalArgumentException("executionStatus is required");
        consume(message.executionStatus);
    }

    // local alias of a @NotNull Message field with if-throw
    void aliasedMessageField(CrawlResultMessage message) {
        var status = message.executionStatus;
        if (status == null) throw new IllegalArgumentException("executionStatus is required");
        consume(status);
    }

    // nested DTO bean field with if-throw
    void nestedBeanField(CrawlResultMessage message) {
        if (message.keywordResult.priority == null) throw new IllegalArgumentException("priority is required");
        consume(message.keywordResult.priority);
    }

    private void consume(Object value) {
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
        public Priority priority = Priority.P0;
    }
}

@interface NotNull {
}
