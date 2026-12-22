public class PrivateHelperLocalityTransitiveNegative {
    public String render(String id) {
        return formatSummary(id);
    }

    private String formatSummary(String id) {
        return decorate(id.toUpperCase());
    }

    private String decorate(String text) {
        return "[" + text + "]";
    }
}
