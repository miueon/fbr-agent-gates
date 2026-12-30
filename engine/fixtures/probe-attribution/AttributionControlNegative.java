public class AttributionControlNegative {
    public String labelStatus(String status) {
        return switch (status) {
            case "ACTIVE" -> "active";
            default -> "unknown";
        };
    }
}
