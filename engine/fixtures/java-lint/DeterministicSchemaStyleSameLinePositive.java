import core.framework.mongo.Collection;
import core.framework.mongo.Field;
import java.time.ZonedDateTime;

@Collection(name = "same_line_probes")
public class DeterministicSchemaStyleSameLinePositive {
    @Field(name = "created_time") public ZonedDateTime createdTime; public String note;
}
