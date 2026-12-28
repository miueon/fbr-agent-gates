public class TrivialPrivateForwardingHelperPositiveService {
    public String label(String id) {
        return fetchLabel(id);
    }

    private String fetchLabel(String id) {
        return Lookup.describe(id);
    }
}
