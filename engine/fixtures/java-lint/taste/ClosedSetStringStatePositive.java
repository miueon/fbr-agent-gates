package app.taste;

public class ClosedSetStringStatePositive {
    public int weight(String campaignStatus) {
        if ("running".equals(campaignStatus)) {
            return 1;
        }
        if ("paused".equals(campaignStatus)) {
            return 2;
        }
        if ("deactivated".equals(campaignStatus)) {
            return 3;
        }
        return 0;
    }
}
