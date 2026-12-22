public class AnnotationOwnedValidationNullPositiveService {
    void validate(ImportRequest request) {
        if (request.account == null) {
            throw new IllegalArgumentException("account required");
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
