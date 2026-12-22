public class BindTargetStaticMethodPositive {
    private final String endpoint;

    public BindTargetStaticMethodPositive(String endpoint) {
        this.endpoint = endpoint;
    }

    public String endpoint() {
        return endpoint;
    }

    public static String normalizeHost(String host) {
        return host;
    }
}
