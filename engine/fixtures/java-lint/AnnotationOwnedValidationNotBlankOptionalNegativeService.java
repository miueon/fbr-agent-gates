public class AnnotationOwnedValidationNotBlankOptionalNegativeService {
    void validate(ImportRequest request) {
        if (request.linkUrl == null) {
            throw new IllegalArgumentException("linkUrl may still be null");
        }
    }
}

class ImportRequest {
    @NotBlank
    String linkUrl;
}

@interface NotBlank {
}
