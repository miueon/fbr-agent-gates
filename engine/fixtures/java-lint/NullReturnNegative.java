public class NullReturnNegative {
    private String render(boolean enabled) {
        return enabled ? "ok" : null;
    }
}
