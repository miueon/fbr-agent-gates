import java.time.ZoneOffset;
import java.util.List;
import java.util.Objects;
import java.util.function.Predicate;

public class FullyQualifiedNamesImportOnlyNegative {
    List<String> ids() {
        return List.of(ZoneOffset.UTC.getId());
    }

    boolean hasValue(String value) {
        return Objects.nonNull(value);
    }

    Predicate<String> predicate() {
        return Objects::nonNull;
    }
}
