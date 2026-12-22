import java.util.stream.Stream;

public class MultiStageStreamMapFilterTwoStageNegative {
    Stream<String> streamValues() {
        return Stream.of(" a ", " bb ");
    }

    java.util.List<String> render() {
        return streamValues()
            .map(String::trim)
            .filter(value -> value.length() > 1)
            .toList();
    }
}
