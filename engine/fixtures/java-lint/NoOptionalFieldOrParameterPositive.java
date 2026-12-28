import java.util.Optional;

public class NoOptionalFieldOrParameterPositive {
    private Optional<String> cursorOpt;

    public void sync(Optional<String> cursor) {
    }
}
