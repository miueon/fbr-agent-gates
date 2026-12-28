import java.util.Optional;

public class NoOptionalFieldOrParameterNegative {
    @SuppressWarnings("no-optional-field-or-parameter")
    private Optional<String> legacyCursorOpt;

    public Optional<String> find(String id) {
        Optional<String> cursorOpt = Optional.empty();
        return cursorOpt;
    }
}
