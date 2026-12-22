import core.framework.api.validate.NotNull;
import core.framework.kafka.MessagePublisher;

// Positive: both the local-var path (fire) and the private-builder path (fireBuilder)
// leave @NotNull fields unassigned before publish. The rule must fire on both call sites.
public class NotNullFieldUnassignedBeforePublishPositive {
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
        publisher.publish(msg);
    }

    private void fireBuilder() {
        publisher.publish(build());
    }

    private Message build() {
        var msg = new Message();
        msg.tenantId = "t1";
        return msg;
    }
}
