public class OrphanPrivateHelperOverloadPositive {
    public String render(String id) {
        return format(id);
    }

    private String format(String value) {
        return "[" + value + "]";
    }

    private String format(int count) {
        return String.valueOf(count);
    }
}
