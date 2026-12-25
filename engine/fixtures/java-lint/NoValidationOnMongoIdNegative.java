import core.framework.api.validate.NotNull;
import core.framework.mongo.Id;

public class NoValidationOnMongoIdNegative {
    @Id
    public String id;

    @NotNull
    public String name;

    @jakarta.persistence.Id
    @NotNull
    public String legacyId;
}
