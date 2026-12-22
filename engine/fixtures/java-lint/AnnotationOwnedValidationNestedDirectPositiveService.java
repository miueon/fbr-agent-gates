import java.util.List;

public class AnnotationOwnedValidationNestedDirectPositiveService {
    String selectedLocationId(ImportRequest request) {
        if (Strings.isBlank(request.account.selectedLocationId)) {
            throw new IllegalArgumentException("selected location required");
        }
        return request.account.selectedLocationId;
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
