public class NoDefaultOnExhaustiveSwitchNegative {
    static String label(StarRating rating) {
        return switch (rating) {
            case ONE -> "one";
            case TWO -> "two";
            default -> "other";
        };
    }

    static String open(String kind) {
        return switch (kind) {
            case "a" -> "a";
            default -> "other";
        };
    }

    static String sealedLabel(SyncOutcome outcome) {
        return switch (outcome) {
            case SyncOutcome.Success success -> "success";
            case SyncOutcome.Failed failed -> "failed";
        };
    }
}

enum StarRating {
    ONE,
    TWO,
    THREE
}

sealed interface SyncOutcome permits SyncOutcome.Success, SyncOutcome.Failed {
    record Success() implements SyncOutcome {
    }

    record Failed() implements SyncOutcome {
    }
}
