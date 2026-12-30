public class AttributionProbeUnownedNegative {
    public String echoStatus(String status) {
        return switch (status) {
            case "ACTIVE" -> status;
            default -> status;
        };
    }
}
