public class PreferSameNameEnumConversionNegative {
    // negative 1: renamed value mapping is a genuine translation
    static Status renamed(WireStatus status) {
        return switch (status) {
            case LEGACY -> Status.CURRENT;
            case CURRENT -> Status.CURRENT;
            case RETIRED -> Status.RETIRED;
        };
    }

    // negative 2: many-to-one merge mapping
    static Status merged(WireStatus status) {
        return switch (status) {
            case LEGACY, CURRENT -> Status.CURRENT;
            case RETIRED -> Status.RETIRED;
        };
    }

    // negative 3: source/target constant sets differ (target has an extra constant)
    static RichStatus widened(WireStatus status) {
        return switch (status) {
            case LEGACY -> RichStatus.LEGACY;
            case CURRENT -> RichStatus.CURRENT;
            case RETIRED -> RichStatus.RETIRED;
        };
    }

    // negative 4: one non-identity branch
    static Status partiallyRenamed(WireStatus status) {
        return switch (status) {
            case LEGACY -> Status.LEGACY;
            case CURRENT -> Status.CURRENT;
            case RETIRED -> Status.CURRENT;
        };
    }

    // negative 5: computation / side effect in a branch
    static Status computed(WireStatus status) {
        return switch (status) {
            case LEGACY -> logAndMap();
            case CURRENT -> Status.CURRENT;
            case RETIRED -> Status.RETIRED;
        };
    }

    // negative 6: business switch returning non-enum values
    static int weight(WireStatus status) {
        return switch (status) {
            case LEGACY -> 1;
            case CURRENT -> 2;
            case RETIRED -> 3;
        };
    }

    private static Status logAndMap() {
        return Status.CURRENT;
    }
}

enum WireStatus {
    LEGACY,
    CURRENT,
    RETIRED
}

enum Status {
    LEGACY,
    CURRENT,
    RETIRED
}

enum RichStatus {
    LEGACY,
    CURRENT,
    RETIRED,
    NEW
}
