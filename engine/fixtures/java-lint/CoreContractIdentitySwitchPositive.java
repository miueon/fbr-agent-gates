public class CoreContractIdentitySwitchPositive {
    public String echoStatus(String status) {
        return switch (status) {
            case "ACTIVE" -> status;
            case "SUSPENDED" -> status;
            default -> status;
        };
    }
}

class StatusMessage {
}
