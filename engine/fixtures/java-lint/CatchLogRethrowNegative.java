public class CatchLogRethrowNegative {
    public String label(String id) {
        return withMarker(id) + withContext(id) + withTranslation(id) + withHandling(id);
    }

    private String withMarker(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            LOGGER.error(Markers.errorCode("LOOKUP_FAILED"), "lookup failed for={}", id, e);
            throw e;
        }
    }

    private String withContext(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            LOGGER.warn("lookup failed", e);
            throw e;
        }
    }

    private String withTranslation(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            LOGGER.warn("lookup failed");
            throw new IllegalStateException("lookup failed", e);
        }
    }

    private String withHandling(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            LOGGER.warn("lookup failed");
            return "fallback";
        }
    }
}
