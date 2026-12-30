import core.framework.api.validate.NotNull;
import core.framework.db.Repository;

// R4 (issue 039): an unresolved helper called only AFTER the sink cannot have assigned anything
// before it, so the sink still reports. Unknowns excuse only when they precede the sink.
public class NotNullFieldUnassignedHelperAfterSinkPositive {
    public static class Entity {
        @NotNull
        public String id;
        @NotNull
        public String requiredField;
    }

    private final Repository<Entity> entityRepository = null;

    private void helperAfterSinkReports() {
        var entity = new Entity();
        entity.id = "e1";
        entityRepository.insert(entity);          // requiredField unassigned -> FIRE (R4)
        attachExtra(entity);                      // unresolved helper after the sink: no excuse
    }

    Entity attachExtra(Entity entity) {
        return entity;
    }
}
