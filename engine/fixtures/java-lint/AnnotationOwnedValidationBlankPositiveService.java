public class AnnotationOwnedValidationBlankPositiveService {
    void validate(ImportRequest request) {
        if (Strings.isBlank(request.account.selectedLocationId)) {
            throw new IllegalArgumentException("selected location required");
        }
    }
}

class ImportRequest {
    @NotNull
    Account account;

    static class Account {
        @NotNull
        @NotBlank
        String selectedLocationId;
    }
}

@interface NotNull {
}

@interface NotBlank {
}

class Strings {
    static boolean isBlank(String value) {
        return value == null || value.trim().isEmpty();
    }
}
