import java.util.List;

public class AnnotationOwnedValidationElementBlankNegativeService {
    List<String> validate(ImportRequest.Account account) {
        return account.locationIds.stream()
            .peek(locationId -> {
                if (Strings.isBlank(locationId)) {
                    throw new IllegalArgumentException("location id required");
                }
            })
            .toList();
    }
}

class ImportRequest {
    static class Account {
        @NotNull
        @Size(min = 1)
        List<String> locationIds = List.of();
    }
}

@interface NotNull {
}

@interface Size {
    int min();
}

class Strings {
    static boolean isBlank(String value) {
        return value == null || value.trim().isEmpty();
    }
}
