import java.util.stream.Stream;

public class MultiStageStreamFilterMapFilterPositive {
    Stream<String> streamValues() {
        return Stream.of(" a ", " bb ", " ccc ");
    }

    java.util.List<String> render() {
        return streamValues()
            .filter(value -> value.length() > 2)
            .map(String::trim)
            .filter(value -> !value.isBlank())
            .toList();
    }
}
