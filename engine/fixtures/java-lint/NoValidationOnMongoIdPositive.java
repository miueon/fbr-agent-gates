import core.framework.api.validate.NotBlank;
import core.framework.api.validate.NotNull;
import core.framework.mongo.Id;

public class NoValidationOnMongoIdPositive {
    @NotNull
    @NotBlank
    @Id
    public String id;
}
