import core.framework.api.validate.NotNull;
import core.framework.db.Column;
import core.framework.db.PrimaryKey;

public class DbPrimaryKeyNoNotNullPositive {
    @PrimaryKey
    @NotNull
    @Column(name = "id")
    public String id;
}
