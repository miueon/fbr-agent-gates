public class CatchReturnNullPositive {
    public String label(String id) {
        return describe(id) + fallback() + logThenReturnNull(id);
    }

    private String describe(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            return null;
        }
    }

    private static String fallback() {
        try {
            return Lookup.describe("fallback");
        } catch (RuntimeException e) {
            return null;
        }
    }

    private String logThenReturnNull(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            LOGGER.warn("lookup failed for {}", id);
            return null;
        }
    }
}
