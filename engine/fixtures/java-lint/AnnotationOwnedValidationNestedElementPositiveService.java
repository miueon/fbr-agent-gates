import java.util.List;

public class AnnotationOwnedValidationNestedElementPositiveService {
    List<ImportRequest.Item> invalidItems(ImportRequest request) {
        return request.items.stream()
            .filter(item -> Strings.isBlank(item.code))
            .toList();
    }
}

class ImportRequest {
    @NotNull
    @Size(min = 1)
    List<Item> items = List.of();

    static class Item {
        @NotNull
        @NotBlank
        String code;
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
