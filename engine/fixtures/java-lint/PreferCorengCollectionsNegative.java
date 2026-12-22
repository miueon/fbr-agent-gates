import java.util.HashMap;
import java.util.List;
import java.util.Map;

public class PreferCorengCollectionsNegative {
    void compliant(String id, int capacity, Map<String, String> sourceMap) {
        List<String> items = Lists.newArrayList();
        Map<String, String> valueByNameMap = Maps.newHashMap();
        Map<String, String> sizedNameToValueMap = Maps.newHashMapWithExpectedSize(16);
        Map<String, String> byCapacityMap = new HashMap<>(capacity);
        Map<String, String> copiedNameToValueMap = new HashMap<>(sourceMap);
        String text = Strings.format("id {}", id);
    }
}
