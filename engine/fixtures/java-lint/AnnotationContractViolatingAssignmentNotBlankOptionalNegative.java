public class AnnotationContractViolatingAssignmentNotBlankOptionalNegative {
    void assignNull() {
        var request = new ImportRequest();
        request.siteUrl = null;
    }
}

class ImportRequest {
    @NotBlank
    String siteUrl;
}

@interface NotBlank {
}
