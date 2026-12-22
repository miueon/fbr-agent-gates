import core.framework.cache.Cache;

public class CacheLoaderNoNullNegative {
    Cache<String> cache;

    String direct(String id) {
        return cache.get(id, key -> "value");
    }
}
