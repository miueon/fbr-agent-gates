import core.framework.api.json.Property;
import core.framework.mongo.Collection;
import java.time.ZonedDateTime;

@Collection(name = "audit_probes")
public class DeterministicSchemaStyleAuditNegative {
    @Property(name = "display_name")
    public String displayName;
    @Property(name = "created_by")
    public String createdBy;
    @Property(name = "created_time")
    public ZonedDateTime createdTime;
    @Property(name = "updated_by")
    public String updatedBy;
    @Property(name = "updated_time")
    public ZonedDateTime updatedTime;
    @Property(name = "window_start")
    public ZonedDateTime windowStart;
}
