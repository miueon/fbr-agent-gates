import java.util.Map;

public class CacheLoaderNoNullNearMissNegative {
    Map<String, String> cache;

    String direct(String id) {
        return cache.get(id);
    }
}
