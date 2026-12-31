import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.Map;
import java.util.Optional;

public class ContainerResolvedTypePositive {
    void validate() {
        Registry entries = new RegistryImpl();
        Optional locationId = Optional.empty();
        NamedCollection current = new NamedCollectionImpl();
        entries.size();
        locationId.isPresent();
        current.size();
    }
}

interface Registry extends Map {
}

interface NamedCollection extends Collection {
}

class RegistryImpl extends HashMap implements Registry {
}

class NamedCollectionImpl extends ArrayList implements NamedCollection {
}
