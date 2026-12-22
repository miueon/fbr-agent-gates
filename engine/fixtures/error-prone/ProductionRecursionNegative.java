import java.util.List;
import java.util.stream.Stream;

public class ProductionRecursionNegative {
    List<String> normalized(List<List<String>> groups) {
        return groups.stream()
            .flatMap(List::stream)
            .map(String::trim)
            .collect(java.util.stream.Collectors.toList());
    }

    int total(List<Integer> values) {
        return values.stream().reduce(0, Integer::sum);
    }

    List<Integer> countdown(int start) {
        return Stream.iterate(start, value -> value - 1)
            .takeWhile(value -> value >= 0)
            .toList();
    }
}
