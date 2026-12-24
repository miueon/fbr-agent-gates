public class ExceptionBranchReturnNegative {
    String resolve(String id) {
        return genericException(id) + runtimeException(id) + throwable(id) + duplicateKeyRace(id) + boundaryTranslation(id)
            + rethrow(id) + logThenReturn(id) + returnsNull(id) + methodCallReturn(id);
    }

    private String genericException(String id) {
        try {
            return Lookup.describe(id);
        } catch (Exception e) {
            return "missing";
        }
    }

    private String runtimeException(String id) {
        try {
            return Lookup.describe(id);
        } catch (RuntimeException e) {
            return "missing";
        }
    }

    private String throwable(String id) {
        try {
            return Lookup.describe(id);
        } catch (Throwable e) {
            return "missing";
        }
    }

    private long duplicateKeyRace(String id) {
        try {
            return Counter.increment(id);
        } catch (DuplicateKeyException e) {
            return 0L;
        }
    }

    private String boundaryTranslation(String id) {
        try {
            return Lookup.describe(id);
        } catch (ExternalGatewayException e) {
            return translate(id);
        }
    }

    private String rethrow(String id) {
        try {
            return Lookup.describe(id);
        } catch (EntryNotFoundException e) {
            throw new IllegalStateException("missing entry", e);
        }
    }

    private String logThenReturn(String id) {
        try {
            return Lookup.describe(id);
        } catch (EntryNotFoundException e) {
            LOGGER.warn("entry missing: {}", id);
            return "missing";
        }
    }

    private String returnsNull(String id) {
        try {
            return Lookup.describe(id);
        } catch (EntryNotFoundException e) {
            return null;
        }
    }

    private String methodCallReturn(String id) {
        try {
            return Lookup.describe(id);
        } catch (EntryNotFoundException e) {
            return Lookup.defaultLabel();
        }
    }
}
