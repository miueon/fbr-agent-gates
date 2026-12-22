package app.example.api;

import core.framework.api.json.Property;
import java.time.ZonedDateTime;

public class DeterministicSchemaStyleApiPositive {
    @Property(name = "startedAt")
    public ZonedDateTime startedAt;
}
