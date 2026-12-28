import core.framework.api.validate.NotBlank;
import core.framework.api.validate.Size;
import core.framework.db.Column;
import core.framework.db.PrimaryKey;

public class DbPrimaryKeyValidationPositive {
    @PrimaryKey
    @NotBlank
    @Size
    @Column(name = "id")
    public String id;
}
