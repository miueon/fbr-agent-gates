import core.framework.api.validate.NotNull;
import core.framework.db.Repository;

// Paired control for assignment-order sensitivity (issue 039 C4). The required field is assigned
// only AFTER the validation sink call, so at the boundary it is still unassigned by assignment
// evidence; the sink must stay silent to reject an order-insensitive repair that fires on any
// assignment found anywhere in the method.
public class NotNullFieldUnassignedAfterSinkRepositoryNegative {
    public static class Entity {
        @NotNull
        public String id;
        @NotNull
        public String requiredField;
    }

    private final Repository<Entity> entityRepository = null;

    private void assignmentAfterSinkStaysSilent() {
        var entity = new Entity();
        entity.id = "e1";
        entityRepository.insert(entity);          // requiredField unassigned at the sink -> NO fire for C4 control
        entity.requiredField = "v1";              // assigned only after the sink: must not retroactively fire
    }
}
