import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

public class MutationOnlyLocalNegative {
    String createAccountSession(String accountId) {
        var params = new HashMap<String, Object>();
        params.put("account", accountId);
        return callApi(params);
    }

    String consumedMutation(String key) {
        var values = new HashMap<String, String>();
        String previous = values.put(key, key);
        return previous;
    }

    List<String> lambdaCapture() {
        var names = new ArrayList<String>();
        Runnable adder = () -> names.add("a");
        Runnable blockAdder = () -> {
            names.add("b");
        };
        adder.run();
        blockAdder.run();
        return List.of();
    }

    String readBack(String key) {
        var settings = new HashMap<String, String>();
        settings.put(key, key);
        return settings.get(key);
    }

    String reassignmentEscape(String key, HashMap<String, String> shared) {
        var buffer = new HashMap<String, String>();
        buffer = shared;
        return buffer.toString();
    }

    String chainedBuilder(String name) {
        var label = new StringBuilder();
        label.append(name).append(":");
        return label.toString();
    }

    String copyIsNotFresh(Map<String, Object> source) {
        var copy = source;
        return copy.toString();
    }

    String fieldNotLocal(String key) {
        this.settings = new HashMap<String, String>();
        this.settings.put(key, key);
        return key;
    }

    String neverReferenced() {
        var unused = new HashMap<String, String>();
        return "";
    }

    Map<String, String> settings;

    private static String callApi(Map<String, Object> params) {
        return params.toString();
    }
}
