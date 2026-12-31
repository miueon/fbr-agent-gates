import core.framework.api.json.Property;
import core.framework.mongo.Collection;
import java.time.ZonedDateTime;

@Collection(name = "audit_probes")
public class DeterministicSchemaStyleAuditPositive {
    @Property(name = "display_name")
    public String displayName;
    @Property(name = "updated_time")
    public ZonedDateTime updatedTime;
    @Property(name = "note")
    public String note;
    @Property(name = "created_time")
    public ZonedDateTime createdTime;
}
