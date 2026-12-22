import core.framework.db.Column;
import core.framework.db.PrimaryKey;

public class DbPrimaryKeyNoNotNullNegative {
    @PrimaryKey
    @Column(name = "id")
    public String id;
}
