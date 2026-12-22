import core.framework.api.json.Property;
import java.time.ZonedDateTime;

public class DeterministicSchemaStyleUnownedPropertyNegative {
    @Property(name = "startedAt")
    public ZonedDateTime startedAt;
}
