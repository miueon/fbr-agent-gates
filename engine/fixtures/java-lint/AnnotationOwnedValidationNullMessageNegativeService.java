public class AnnotationOwnedValidationNullMessageNegativeService {
    // genuinely nullable message field keeps the explicit null check meaningful
    void nullableMessageField(RawResultMessage message) {
        if (message.executionStatus == null) throw new IllegalArgumentException("executionStatus is required");
        consume(message.executionStatus);
    }

    // @NotNull on a non-contract implementation class is not a trusted provenance source
    void entityField(ServiceConfig config) {
        if (config.executionStatus == null) throw new IllegalArgumentException("executionStatus is required");
        consume(config.executionStatus);
    }

    private void consume(Object value) {
    }
}

class RawResultMessage {
    public String executionStatus;
}

class ServiceConfig {
    @NotNull
    public String executionStatus;
}

@interface NotNull {
}
