public class TrivialPrivateForwardingHelperNegativeService {
    public String label(String id) {
        return normalized(id) + hasText(id) + compound(id);
    }

    private String normalized(String id) {
        return id.trim();
    }

    private boolean hasText(String id) {
        return id != null && !id.isBlank();
    }

    private String compound(String id) {
        return Lookup.describe(id.trim());
    }
}
