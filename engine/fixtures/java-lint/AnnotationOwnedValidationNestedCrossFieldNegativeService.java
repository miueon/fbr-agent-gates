import java.util.List;

public class AnnotationOwnedValidationNestedCrossFieldNegativeService {
    String selectedLocationId(ImportRequest request) {
        if (!request.account.locationIds.contains(request.account.selectedLocationId)) {
            throw new IllegalArgumentException("selected location must belong to location ids");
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
