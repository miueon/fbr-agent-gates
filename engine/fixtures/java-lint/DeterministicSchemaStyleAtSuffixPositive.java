import core.framework.api.json.Property;
import core.framework.mongo.Collection;
import java.time.ZonedDateTime;

@Collection(name = "audit_probes")
public class DeterministicSchemaStyleAtSuffixPositive {
    @Property(name = "created_at")
    public ZonedDateTime createdAt;
    @Property(name = "window_start")
    public ZonedDateTime windowStart;
}
