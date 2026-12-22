import java.util.List;

public class AnnotationOwnedValidationCrossFieldNegativeService {
    void validate(ImportRequest.Account account) {
        if (!account.locationIds.contains(account.selectedLocationId)) {
            throw new IllegalArgumentException("selected location must be included");
        }
    }
}

class ImportRequest {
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
