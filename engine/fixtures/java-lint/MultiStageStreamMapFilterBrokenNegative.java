import java.util.stream.Stream;

public class MultiStageStreamMapFilterBrokenNegative {
    Stream<String> streamValues() {
        return Stream.of(" a ", " bb ");
    }

    java.util.List<String> render() {
        return streamValues()
            .map(String::trim)
            .flatMap(value -> Stream.of(value, value.toUpperCase()))
            .filter(value -> value.length() > 1)
            .toList();
    }
}
