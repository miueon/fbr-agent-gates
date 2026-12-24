public class CatchReturnNullNegative {
    public String label(String id) {
        return publicCatch(id) + nullableCatch(id) + catchRethrows(id) + catchReturnsValue(id)
            + returnsNullOutsideCatch(id) + lambdaReturnsNull(id);
    }

    public String publicCatch(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            return null;
        }
    }

    @Nullable
    private String nullableCatch(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            return null;
        }
    }

    private String catchRethrows(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            throw new IllegalStateException("lookup failed", e);
        }
    }

    private String catchReturnsValue(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            return "unknown";
        }
    }

    private String returnsNullOutsideCatch(String id) {
        if (id == null) {
            return null;
        }
        return Lookup.describe(id);
    }

    private String lambdaReturnsNull(String id) {
        return Optional.ofNullable(id).map(value -> null).orElse("unknown");
    }
}
