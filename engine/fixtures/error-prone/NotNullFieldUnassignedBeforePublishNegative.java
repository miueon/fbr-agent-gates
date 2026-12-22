import core.framework.api.validate.NotNull;
import core.framework.kafka.MessagePublisher;

// Negative: every @NotNull field is unconditionally assigned before publish, in both the
// local-var and the private-builder paths. The rule must NOT fire.
public class NotNullFieldUnassignedBeforePublishNegative {
    public static class Message {
        @NotNull
        public String tenantId;
        @NotNull
        public String periodBegin;
        @NotNull
        public String periodEnd;
    }

    private final MessagePublisher<Message> publisher = null;

    private void fire() {
        var msg = new Message();
        msg.tenantId = "t1";
        msg.periodBegin = "2026-01-01";
        msg.periodEnd = "2026-01-31";
        publisher.publish(msg);
    }

    private void fireBuilder() {
        publisher.publish(build());
    }

    private Message build() {
        var msg = new Message();
        msg.tenantId = "t1";
        msg.periodBegin = "2026-01-01";
        msg.periodEnd = "2026-01-31";
        return msg;
    }
}
