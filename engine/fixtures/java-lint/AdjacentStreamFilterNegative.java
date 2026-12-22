import java.util.Optional;

public class AdjacentStreamFilterNegative {
    Optional<String> render(Optional<String> value) {
        return value.filter(text -> !text.isBlank());
    }
}
