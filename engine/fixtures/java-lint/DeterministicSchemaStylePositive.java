import core.framework.api.json.Property;
import core.framework.inject.Inject;
import core.framework.mongo.Collection;
import java.time.Instant;

@Collection(name = "BadCollections")
class DeterministicSchemaStylePositive {
    @Inject
    Object first;

    @Inject
    Object second;
    @Property(name = "startedAt")
    Instant started;
    @Property(name = "displayName")
    String displayName;

    void execute(
        String input
    ) {
    }

    enum Status {
        @Deprecated ACTIVE
    }
}
