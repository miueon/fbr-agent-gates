import java.util.stream.Stream;

public class AdjacentStreamFilterPositive {
    Stream<String> streamValues() {
        return Stream.of("a", "bb", "ccc");
    }

    java.util.List<String> render() {
        return streamValues()
            .filter(value -> value.length() > 0)
            .filter(value -> value.length() > 1)
            .toList();
    }
}
