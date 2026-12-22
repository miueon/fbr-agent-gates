import java.util.stream.Stream;

public class MultiStageStreamMapFilterPurePositive {
    Stream<String> streamValues() {
        return Stream.of(" a ", " b ");
    }

    java.util.List<String> render() {
        return streamValues()
            .map(String::trim)
            .map(String::toUpperCase)
            .map(value -> "[" + value + "]")
            .toList();
    }
}
