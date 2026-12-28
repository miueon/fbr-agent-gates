package app.example.domain;

import core.framework.db.Column;
import core.framework.db.PrimaryKey;
import core.framework.db.Table;
import java.time.LocalDate;
import java.time.ZonedDateTime;

@Table(name = "orders_057")
public class DeterministicSchemaPersistencePositive {
    @PrimaryKey
    @Column(name = "orderId")
    public String orderId;

    @Column(name = "created_at")
    public ZonedDateTime createdAt;

    @Column(name = "biz_date")
    public LocalDate bizDate;
}
