public class AnnotationContractViolatingAssignmentNotBlankPositive {
    void assignBlank() {
        var response = new UpdateResponse();
        response.slug = "";
    }
}

class UpdateResponse {
    @NotNull
    @NotBlank
    String slug;
}

@interface NotNull {
}

@interface NotBlank {
}
