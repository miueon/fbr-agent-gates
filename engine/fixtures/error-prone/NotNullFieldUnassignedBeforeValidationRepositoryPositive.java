import core.framework.api.validate.NotNull;
import core.framework.db.Repository;
import core.framework.mongo.MongoCollection;

// Positive: Repository full-update ops validate the whole entity, so an unassigned @NotNull field
// fires; partialUpdate intentionally validates partially (core-ng skips nulls there) and must NOT fire;
// batchInsert takes a List and is out of scope (element construction is elsewhere) and must NOT fire.
public class NotNullFieldUnassignedBeforeValidationRepositoryPositive {
    public static class Entity {
        @NotNull
        public String id;
        @NotNull
        public String requiredField;
    }

    private final Repository<Entity> entityRepository = null;
    private final MongoCollection<Entity> entityCollection = null;

    private void fireInsert() {
        var entity = new Entity();
        entity.id = "e1";
        entityRepository.insert(entity);          // requiredField unassigned -> FIRE
    }

    private void fireUpsert() {
        var entity = new Entity();
        entity.id = "e1";
        entityRepository.upsert(entity);          // requiredField unassigned -> FIRE
    }

    private void fireMongoInsert() {
        var entity = new Entity();
        entity.id = "e1";
        entityCollection.insert(entity);          // requiredField unassigned -> FIRE (mongo validates too)
    }

    // partialUpdate passes partial=true to Validator, so null @NotNull fields are allowed -> NO fire.
    private void partialUpdateSilentSkip() {
        var patch = new Entity();
        patch.id = "e1";
        entityRepository.partialUpdate(patch);    // must NOT fire even though requiredField is null
    }
}
