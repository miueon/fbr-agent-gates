public class ManualBlankCheckNegative {
    public String label(String text) {
        if (text == null || text.isEmpty()) {
            return "unnamed";
        }
        return text;
    }

    public boolean hasItems(java.util.List values) {
        return values == null || values.isEmpty();
    }

    public boolean singleIsBlank(String text) {
        return text.isBlank();
    }

    public boolean mixedReceiver(String left, String right) {
        return left == null || right.isBlank();
    }

    private boolean helperIsBlank(String value) {
        return value == null || value.isBlank();
    }
}
