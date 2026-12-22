import java.util.stream.Collectors;
import java.util.stream.Stream;

public class CollectorsToListPositive {
    Stream<String> streamValues() {
        return Stream.of("a", "b");
    }

    java.util.List<String> render() {
        return streamValues().collect(Collectors.toList());
    }
}
