import core.framework.api.json.Property;
import core.framework.inject.Inject;
import core.framework.mongo.Collection;
import core.framework.mongo.Field;
import java.time.Duration;
import java.time.LocalDate;
import java.time.LocalTime;

@Collection(name = "people")
class DeterministicSchemaStyleNegative {
    @Inject
    Object first;
    @Inject
    Object second;
    @Property(name = "birth_date")
    LocalDate birthDate;
    @Property(name = "opening_hour")
    LocalTime openingHour;
    @Property(name = "duration")
    Duration duration;
    @Property(name = "epoch")
    long epoch;
    @Property(name = "foreign")
    Instant foreign;
    @Property(name = "events")
    java.util.List<java.time.Instant> events;
    @Field(name = "created_time")
    java.time.ZonedDateTime createdTime;
    @Property(name = "updated_time")
    java.time.ZonedDateTime updatedTime;
    static String metadata;

    void execute(String input) {
    }

    static class SeparateInjectionBlocks {
        @Inject
        Object first;

        void boundary() {}

        @Inject
        Object second;
    }

    enum Status {
        @Deprecated
        ACTIVE
    }

    static class Instant {}
}
