import java.util.List;
import java.util.Map;

public class ParameterMutationPositive {
    void mutate(String name, List<String> names, Map<String, String> mappings) {
        name = name.trim();
        names.add(name);
        mappings.put("key", name);
    }
}
