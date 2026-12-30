import core.framework.api.validate.NotNull;
import core.framework.db.Repository;

// R6 (issue 039): sink1 then assignment then sink2 on the same object. Only sink1 reports,
// because its prefix lacks the assignment; sink2's prefix includes it and stays silent.
public class NotNullFieldUnassignedTwoSinksPositive {
    public static class Entity {
        @NotNull
        public String id;
        @NotNull
        public String requiredField;
    }

    private final Repository<Entity> entityRepository = null;

    private void twoSinks() {
        var entity = new Entity();
        entity.id = "e1";
        entityRepository.insert(entity);          // requiredField unassigned -> FIRE (R6 sink1)
        entity.requiredField = "v1";
        entityRepository.insert(entity);          // assigned before this sink -> silent (R6 sink2)
    }
}
