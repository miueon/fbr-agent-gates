import java.util.HashMap;
import java.util.Map;

public class MutationOnlyLocalPositive {
    String createAccount() {
        var accountParams = newHashMap();
        accountParams.put("country", "US");
        accountParams.put("type", "standard");
        return callApi(Map.of());
    }

    String buildLabel(String name) {
        var label = new StringBuilder();
        label.append(name);
        label.append(":");
        return name;
    }

    String loadSettings(String key) {
        var settings = new HashMap<String, String>();
        settings.put(key, key);
        return key;
    }

    private static <K, V> Map<K, V> newHashMap() {
        return new HashMap<>();
    }

    private static String callApi(Map<String, Object> params) {
        return params.toString();
    }
}
