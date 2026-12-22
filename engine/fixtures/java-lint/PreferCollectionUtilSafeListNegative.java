import java.util.List;

public class PreferCollectionUtilSafeListNegative {
    List<String> values(List<String> ids) {
        return CollectionUtil.safeList(ids);
    }
}

class CollectionUtil {
    static <E> List<E> safeList(List<E> list) {
        return null;
    }
}
