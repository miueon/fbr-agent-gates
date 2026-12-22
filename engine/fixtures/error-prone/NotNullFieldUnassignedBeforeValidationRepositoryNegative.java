import core.framework.api.validate.NotNull;
import core.framework.db.Repository;
import core.framework.mongo.MongoCollection;

// Negative: every @NotNull field is assigned before each validating boundary call. No fire.
public class NotNullFieldUnassignedBeforeValidationRepositoryNegative {
    public static class Entity {
        @NotNull
        public String id;
        @NotNull
        public String requiredField;
    }

    private final Repository<Entity> entityRepository = null;
    private final MongoCollection<Entity> entityCollection = null;

    private void allAssignedInsert() {
        var entity = new Entity();
        entity.id = "e1";
        entity.requiredField = "v1";
        entityRepository.insert(entity);
    }

    private void allAssignedMongoReplace() {
        var entity = new Entity();
        entity.id = "e1";
        entity.requiredField = "v1";
        entityCollection.replace(entity);
    }
}
