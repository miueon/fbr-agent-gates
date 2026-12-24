public class NoRedundantBlankHelperNegative {
    public String label(String text) {
        return isTrimmedEmpty(text) || isEmptyOnly(text) || isEmptyWithExtraCondition(text, false) || isWrappedBlank(text)
            || singleOperand(text) || differentParameters(text, text) || multiStatement(text) || isBlankish(text)
            ? "unnamed"
            : text;
    }

    private boolean isTrimmedEmpty(String value) {
        return value == null || value.trim().isEmpty();
    }

    private boolean isEmptyOnly(String value) {
        return value.isBlank();
    }

    private boolean isEmptyWithExtraCondition(String value, boolean strict) {
        return value == null || value.isBlank() || strict;
    }

    private boolean isWrappedBlank(String value) {
        return isBlankish(value) && value.length() < 40;
    }

    boolean isBlankish(String value) {
        return value == null || value.isBlank();
    }

    private boolean singleOperand(String value) {
        return value == null;
    }

    private boolean differentParameters(String left, String right) {
        return left == null || right.isBlank();
    }

    private boolean multiStatement(String value) {
        boolean blank = value == null || value.isBlank();
        return blank;
    }
}
