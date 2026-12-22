public class AnnotationContractViolatingAssignmentComputedBlankNearMissNegative {
    void assignComputedBlank() {
        var response = new UpdateResponse();
        response.slug = blankSlug();
    }

    private String blankSlug() {
        return " ";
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
