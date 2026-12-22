public class PrivateHelperLocalityMisplacedPositive {
    public String render(String id) {
        return buildSummary(id);
    }

    public String publish(String summary) {
        return "[" + summary + "]";
    }

    private String buildSummary(String id) {
        return "summary-" + id;
    }
}
