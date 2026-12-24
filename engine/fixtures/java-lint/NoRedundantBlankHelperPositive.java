public class NoRedundantBlankHelperPositive {
    public String label(String text) {
        return isBlankish(text) ? hasText(text) : text.trim();
    }

    private static boolean isBlankish(String value) {
        return value == null || value.isBlank();
    }

    private boolean hasText(String value) {
        return value.isBlank() || value == null;
    }
}
