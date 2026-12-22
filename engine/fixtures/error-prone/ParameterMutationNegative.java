import java.util.ArrayList;
import java.util.List;
import java.util.Locale;

public class ParameterMutationNegative {
    List<String> copy(String name, List<String> names) {
        var normalizedName = name.trim();
        normalizedName = normalizedName.toLowerCase(Locale.ROOT);
        var copiedNames = new ArrayList<>(names);
        copiedNames.add(normalizedName);
        return copiedNames;
    }

    Holder fill(Holder holder, String name) {
        holder.name = name;
        return holder;
    }

    static final class Holder {
        String name;
    }
}
