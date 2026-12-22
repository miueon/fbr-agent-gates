import java.util.List;
import java.util.stream.IntStream;

public class ProductionRecursionIntStreamNegative {
    List<Integer> squares(int size) {
        return IntStream.range(0, size)
            .map(index -> index * index)
            .boxed()
            .toList();
    }

    List<String> pick(List<String> values) {
        return IntStream.iterate(0, index -> index + 1)
            .limit(values.size())
            .mapToObj(values::get)
            .toList();
    }
}
