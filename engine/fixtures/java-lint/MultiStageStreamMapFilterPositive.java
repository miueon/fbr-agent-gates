import java.util.stream.Stream;

public class MultiStageStreamMapFilterPositive {
    Stream<String> streamValues() {
        return Stream.of(" a ", " bb ", " ccc ");
    }

    java.util.List<String> render() {
        return streamValues()
            .map(String::trim)
            .filter(value -> value.length() > 1)
            .map(String::toUpperCase)
            .toList();
    }
}
