import java.util.stream.Stream;

public class AdjacentStreamMapPositive {
    Stream<String> streamValues() {
        return Stream.of(" a ", " b ");
    }

    java.util.List<String> render() {
        return streamValues()
            .map(String::trim)
            .map(String::toUpperCase)
            .toList();
    }
}
