import java.util.List;
import java.util.Optional;

public class AnnotationOwnedValidationOptionalPositiveService {
    String selectedLocationId(ImportRequest request) {
        return Optional.ofNullable(request.account)
            .map(value -> value.selectedLocationId)
            .filter(selectedLocationId -> !Strings.isBlank(selectedLocationId))
            .orElseThrow(() -> new IllegalArgumentException("selected location required"));
    }
}

class ImportRequest {
    @NotNull
    Account account;

    static class Account {
        @NotNull
        @NotBlank
        String selectedLocationId;

        @NotNull
        @Size(min = 1)
        List<String> locationIds = List.of();
    }
}

@interface NotNull {
}

@interface NotBlank {
}

@interface Size {
    int min();
}

class Strings {
    static boolean isBlank(String value) {
        return value == null || value.trim().isEmpty();
    }
}
