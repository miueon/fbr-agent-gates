import core.framework.cache.Cache;
import java.util.Optional;

public class CacheLoaderNoNullPositive {
    Cache<String> cache;

    String direct(String id) {
        return cache.get(id, key -> null);
    }

    String optional(String id, Optional<String> valueOpt) {
        return cache.get(id, key -> valueOpt.orElse(null));
    }
}
