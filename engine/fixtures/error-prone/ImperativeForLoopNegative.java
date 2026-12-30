import java.util.List;
import java.util.stream.IntStream;

public class ImperativeForLoopNegative {
    List<Integer> squares(int size) {
        return IntStream.range(0, size)
            .map(index -> index * index)
            .boxed()
            .toList();
    }

    List<String> render(List<String> values) {
        return values.stream().map(String::trim).toList();
    }

    int total(List<Integer> values) {
        return values.stream().mapToInt(Integer::intValue).sum();
    }

    String joined(List<String> values) {
        return String.join(", ", values);
    }

    List<String> windowed(List<String> values, int width) {
        return IntStream.range(0, values.size() - width + 1)
            .mapToObj(start -> String.join("", values.subList(start, start + width)))
            .toList();
    }
}
