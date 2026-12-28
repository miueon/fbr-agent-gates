public class CatchLogRethrowPositive {
    public String label(String id) {
        return failing(id) + failingWithThrowable(id);
    }

    private String failing(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            LOGGER.warn("lookup failed");
            throw e;
        }
    }

    private String failingWithThrowable(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalStateException e) {
            LOGGER.warn(e);
            throw e;
        }
    }
}
