import core.framework.db.Column;
import core.framework.db.PrimaryKey;
import core.framework.db.Table;

@Table(name = "auto_increment_orders_057")
public class AutoIncrementOrder057 {
    @PrimaryKey(autoIncrement = true)
    @Column(name = "id")
    public Long id;
}
