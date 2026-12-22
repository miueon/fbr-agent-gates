import java.util.Optional;
import java.util.stream.Stream;

public class MultiStageStreamMapFilterTerminalNegative {
    Stream<String> streamValues() {
        return Stream.of(" a ", " bb ");
    }

    Optional<String> render() {
        return streamValues()
            .map(String::trim)
            .filter(value -> value.length() > 1)
            .findFirst()
            .map(String::toUpperCase);
    }
}
