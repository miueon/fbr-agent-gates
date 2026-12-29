public class NoCatchSoleRethrowNegative {
    private String lastFailure;
    private IllegalArgumentException lastFailureException;

    public String label(String id) {
        return logOnly(id) + logWithThrowable(id) + withContext(id) + withMarker(id) + withTranslation(id)
            + withHandling(id) + withAssignment(id) + emptyCatch(id) + throwOther(id) + nestedThrow(id);
    }

    private String logOnly(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            LOGGER.warn("lookup failed");
            throw e;
        }
    }

    private String logWithThrowable(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalStateException e) {
            LOGGER.warn(e);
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

    private String withMarker(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            LOGGER.error(Markers.errorCode("LOOKUP_FAILED"), "lookup failed for={}", id, e);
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

    private String withAssignment(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            lastFailure = id;
            throw e;
        }
    }

    private String emptyCatch(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
        }
        return "missing";
    }

    private String throwOther(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalStateException e) {
            throw lastFailureException;
        }
    }

    private String nestedThrow(String id) {
        try {
            return Lookup.describe(id);
        } catch (IllegalArgumentException e) {
            if (id != null) {
                throw e;
            }
        }
        return "missing";
    }
}
