public class PrivateHelperLocalitySharedNegative {
    public String renderHeader(String title) {
        return normalize(title);
    }

    public String renderFooter(String note) {
        return normalize(note);
    }

    private String normalize(String text) {
        return text.trim().toLowerCase();
    }
}
