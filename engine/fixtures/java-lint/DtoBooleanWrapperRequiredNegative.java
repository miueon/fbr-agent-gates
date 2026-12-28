import core.framework.api.json.Property;

public class GetThingResponse {
    @Property(name = "is_active")
    public Boolean isActive = Boolean.FALSE;

    public boolean localCheck() {
        boolean enabled = true;
        return enabled;
    }
}

class ThingHelper {
    public boolean enabled;
}
