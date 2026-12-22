import java.util.stream.Stream;

public class CollectorsToListNegative {
    Stream<String> streamValues() {
        return Stream.of("a", "b");
    }

    java.util.List<String> render() {
        return streamValues().toList();
    }
}
