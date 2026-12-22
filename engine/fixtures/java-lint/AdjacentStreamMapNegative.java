import java.util.Optional;

public class AdjacentStreamMapNegative {
    Optional<String> render(Optional<String> value) {
        return value.map(String::trim);
    }
}
