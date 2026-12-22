public class OrphanPrivateHelperPositive {
    public String render(String id) {
        return "summary-" + id;
    }

    private String buildSummary(String id) {
        return "summary-" + id;
    }
}
