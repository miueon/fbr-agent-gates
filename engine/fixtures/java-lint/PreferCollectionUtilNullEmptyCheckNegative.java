import java.util.Collection;
import java.util.List;

public class PreferCollectionUtilNullEmptyCheckNegative {
    boolean empty(List<String> values) {
        return CollectionUtil.isEmpty(values);
    }

    boolean present(Collection<String> values) {
        return CollectionUtil.notNullAndEmpty(values);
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
