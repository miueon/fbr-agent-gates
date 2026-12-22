import core.framework.inject.Inject;
import core.framework.redis.Redis;

public class ManagedOwnerPublicStaticPositive {
    @Inject
    Redis redis;

    public String cachedName(String id) {
        return id;
    }

    public static String normalizeKey(String rawKey) {
        return rawKey.trim();
    }
}
