import java.util.ArrayList;
import java.util.List;

public class MutableAccumulatorPositive {
    List<String> render(List<String> values) {
        var result = new ArrayList<String>();
        for (String value : values) {
            result.add(value.trim());
        }
        return result;
    }
}
