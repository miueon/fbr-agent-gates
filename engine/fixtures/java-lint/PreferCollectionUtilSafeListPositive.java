import java.util.List;
import java.util.Optional;

public class PreferCollectionUtilSafeListPositive {
    List<String> values(List<String> ids) {
        return Optional.ofNullable(ids).orElse(List.of());
    }
}

class CollectionUtil {
    static <E> List<E> safeList(List<E> list) {
        return null;
    }
}
