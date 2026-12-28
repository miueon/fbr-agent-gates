package app.example.domain;

import core.framework.db.Column;
import core.framework.db.PrimaryKey;
import core.framework.db.Table;
import core.framework.mongo.Collection;
import core.framework.mongo.Field;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.ZonedDateTime;

@Table(name = "orders_057")
public class DeterministicSchemaPersistenceNegative {
    @PrimaryKey
    @Column(name = "order_id")
    public String orderId;

    @Column(name = "biz_date")
    public LocalDate bizDate;

    @Column(name = "created_time")
    public LocalDateTime createdTime;
}

@Collection(name = "orders_057")
class DeterministicSchemaPersistenceMongoNegative {
    @Field(name = "birth_date")
    public LocalDate birthDate;

    @Field(name = "created_time")
    public ZonedDateTime createdTime;
}
