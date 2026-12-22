import java.util.Optional;

public class MultiStageStreamMapFilterOptionalNegative {
    Optional<String> render(Optional<String> value) {
        return value
            .map(String::trim)
            .filter(text -> !text.isBlank())
            .map(String::toUpperCase);
    }
}
