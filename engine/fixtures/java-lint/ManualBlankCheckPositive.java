public class ManualBlankCheckPositive {
    public String label(String text) {
        if (text == null || text.isBlank()) {
            return "unnamed";
        }
        return text.trim();
    }

    public boolean hasText(CharSequence value) {
        return value == null || value.isBlank();
    }
}
