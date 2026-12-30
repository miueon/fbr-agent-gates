import core.framework.api.validate.NotNull;
import core.framework.kafka.MessagePublisher;

// Paired control for partial/conditional updates (issue 039 C5): a conditional assignment that
// may not reach the sink stays silent because the never-assigned-only contract counts a field as
// covered if it is assigned anywhere in scope. Repair must keep this conservative behavior.
public class NotNullFieldUnassignedConditionalUpdateNegative {
    public static class Message {
        @NotNull
        public String tenantId;
        @NotNull
        public String periodEnd;
    }

    private final MessagePublisher<Message> publisher = null;

    private void conditionalAssignmentStaysSilent(boolean withPeriod) {
        var msg = new Message();
        msg.tenantId = "t1";
        if (withPeriod) {
            msg.periodEnd = "2026-01-31";
        }
        publisher.publish(msg);                   // periodEnd assigned only on one branch -> NO fire
    }
}
