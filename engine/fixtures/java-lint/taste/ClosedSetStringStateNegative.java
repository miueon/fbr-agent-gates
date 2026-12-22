package app.taste;

public class ClosedSetStringStateNegative {
    public int weight(String campaignStatus) {
        if ("running".equals(campaignStatus)) {
            return 1;
        }
        if ("paused".equals(campaignStatus)) {
            return 2;
        }
        return 0;
    }

    public int priority(Status status) {
        return switch (status) {
            case RUNNING -> 1;
            case PAUSED -> 2;
            case DEACTIVATED -> 3;
        };
    }

    public enum Status {
        RUNNING, PAUSED, DEACTIVATED
    }
}
