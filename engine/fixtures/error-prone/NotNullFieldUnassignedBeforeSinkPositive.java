import core.framework.api.validate.NotNull;
import core.framework.db.Repository;

// R2 (issue 039): a @NotNull field assigned only AFTER the validation sink is still null at the
// call, so the sink must report. The later assignment cannot retroactively repair the call.
public class NotNullFieldUnassignedBeforeSinkPositive {
    public static class Entity {
        @NotNull
        public String id;
        @NotNull
        public String requiredField;
    }

    private final Repository<Entity> entityRepository = null;

    private void assignmentAfterSinkReports() {
        var entity = new Entity();
        entity.id = "e1";
        entityRepository.insert(entity);          // requiredField unassigned at the sink -> FIRE (R2)
        entity.requiredField = "v1";              // assigned only after the sink: too late
    }
}
