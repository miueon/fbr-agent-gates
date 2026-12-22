import java.util.List;

public class MutableAccumulatorNegative {
    List<String> render(List<String> values) {
        return values.stream().map(String::trim).toList();
    }
}
