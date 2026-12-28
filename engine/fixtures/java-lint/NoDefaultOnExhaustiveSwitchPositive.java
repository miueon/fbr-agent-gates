public class NoDefaultOnExhaustiveSwitchPositive {
    static String label(StarRating rating) {
        return switch (rating) {
            case ONE -> "one";
            case TWO -> "two";
            case THREE -> "three";
            default -> "other";
        };
    }

    static String labelStatement(StarRating rating) {
        switch (rating) {
            case ONE:
                return "one";
            case TWO:
                return "two";
            case THREE:
                return "three";
            default:
                return "other";
        }
    }

    static String sealedLabel(SyncOutcome outcome) {
        return switch (outcome) {
            case SyncOutcome.Success success -> "success";
            case SyncOutcome.Failed failed -> "failed";
            default -> "other";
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
