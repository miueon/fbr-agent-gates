public class NoCatchSoleRethrowPositive {
    public String label(String id) {
        return failing(id) + failingWithThrowable(id) + failingMultiCatch(id);
    }

    private String failing(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            throw e;
        }
    }

    private String failingWithThrowable(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalStateException e) {
            throw e;
        }
    }

    private String failingMultiCatch(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException | IllegalStateException e) {
            throw e;
        }
    }
}
