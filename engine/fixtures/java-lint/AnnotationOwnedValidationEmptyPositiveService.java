import java.util.List;

public class AnnotationOwnedValidationEmptyPositiveService {
    void validate(ImportRequest.Account account) {
        if (account.locationIds.isEmpty()) {
            throw new IllegalArgumentException("location ids required");
        }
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
