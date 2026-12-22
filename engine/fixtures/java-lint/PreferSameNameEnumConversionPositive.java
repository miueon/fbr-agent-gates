public class PreferSameNameEnumConversionPositive {
    // positive 1: exhaustive same-name identity switch (expression form)
    static Status toStatus(WireStatus status) {
        return switch (status) {
            case ACTIVE -> Status.ACTIVE;
            case INACTIVE -> Status.INACTIVE;
        };
    }

    // positive 2: nested-source enum -> top-level target
    static Priority toPriority(NestedSource.Priority priority) {
        return switch (priority) {
            case LOW -> Priority.LOW;
            case HIGH -> Priority.HIGH;
        };
    }

    // positive 3: top-level source -> nested target
    static WireMessage.Status toMessageStatus(WireStatus status) {
        return switch (status) {
            case ACTIVE -> WireMessage.Status.ACTIVE;
            case INACTIVE -> WireMessage.Status.INACTIVE;
        };
    }

    // positive 4 + 5: helper method whose body is only an identity switch preceded by a redundant null guard
    static Status guarded(WireStatus status) {
        if (status == null) return Status.INACTIVE;
        return switch (status) {
            case ACTIVE -> Status.ACTIVE;
            case INACTIVE -> Status.INACTIVE;
        };
    }

    // statement form of the same identity mapping
    static Status statementForm(WireStatus status) {
        switch (status) {
            case ACTIVE:
                return Status.ACTIVE;
            case INACTIVE:
                return Status.INACTIVE;
        }
        throw new IllegalArgumentException("unreachable");
    }
}

enum WireStatus {
    ACTIVE,
    INACTIVE
}

enum Status {
    ACTIVE,
    INACTIVE
}

enum Priority {
    LOW,
    HIGH
}

class NestedSource {
    enum Priority {
        LOW,
        HIGH
    }
}

class WireMessage {
    enum Status {
        ACTIVE,
        INACTIVE
    }
}
