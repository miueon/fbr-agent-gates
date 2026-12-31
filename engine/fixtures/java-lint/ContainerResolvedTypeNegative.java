import java.util.HashMap;
import java.util.Map;
import java.util.Optional;

public class ContainerResolvedTypeNegative {
    void validate() {
        FooMap foo = new FooMap();
        Registry entriesMap = new RegistryImpl();
        Optional locationIdOpt = Optional.empty();
        foo.size();
        entriesMap.size();
        locationIdOpt.isPresent();
    }
}

class FooMap {
    int size() {
        return 0;
    }
}

interface Registry extends Map {
}

class RegistryImpl extends HashMap implements Registry {
}
