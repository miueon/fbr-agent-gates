import core.framework.api.validate.NotNull;
import core.framework.db.Column;

public class DbPrimaryKeyNoNotNullNearMissNegative {
    @NotNull
    @Column(name = "name")
    public String name;
}
