public class PrivateHelperLocalityOverloadGroupNegative {
    public String summarize(String text) {
        return summarize(text, 10);
    }

    public String summarize(String text, int limit) {
        return truncate(text, limit);
    }

    private String truncate(String text, int limit) {
        return text.substring(0, Math.min(text.length(), limit));
    }
}
