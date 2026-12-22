import core.framework.api.validate.NotNull;
import core.framework.kafka.MessagePublisher;

// Silent skip: @NotNull fields are assigned only inside conditional branches. v1 is sound by
// design and counts a field as covered if it is assigned anywhere in scope, so the rule must
// NOT fire here even though the assignment is technically not on every path. The trade-off is
// stated in the rule contract: never-assigned-only.
public class NotNullFieldUnassignedBeforePublishConditionalNegative {
    public static class Message {
        @NotNull
        public String tenantId;
        @NotNull
        public String periodBegin;
        @NotNull
        public String periodEnd;
    }

    private final MessagePublisher<Message> publisher = null;

    private void fire(boolean withPeriod) {
        var msg = new Message();
        msg.tenantId = "t1";
        if (withPeriod) {
            msg.periodBegin = "2026-01-01";
            msg.periodEnd = "2026-01-31";
        } else {
            msg.periodBegin = "2026-02-01";
            msg.periodEnd = "2026-02-28";
        }
        publisher.publish(msg);
    }
}
