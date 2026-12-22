import java.util.Collection;
import java.util.List;

public class PreferCollectionUtilNullEmptyCheckPositive {
    boolean empty(List<String> values) {
        return values == null || values.isEmpty();
    }

    boolean present(Collection<String> values) {
        return values != null && !values.isEmpty();
    }
}

class CollectionUtil {
    static boolean isEmpty(Collection<?> collection) {
        return false;
    }

    static boolean notNullAndEmpty(Collection<?> collection) {
        return false;
    }
}
