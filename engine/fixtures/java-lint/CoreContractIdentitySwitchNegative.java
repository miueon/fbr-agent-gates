public class CoreContractIdentitySwitchNegative {
    public String labelStatus(String status) {
        return switch (status) {
            case "ACTIVE" -> "active";
            case "SUSPENDED" -> "suspended";
            default -> "unknown";
        };
    }
}

class StatusMessage {
}
