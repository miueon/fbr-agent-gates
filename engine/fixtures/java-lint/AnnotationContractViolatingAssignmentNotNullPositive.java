public class AnnotationContractViolatingAssignmentNotNullPositive {
    void assignNull() {
        var response = new CreateResponse();
        response.id = null;
    }
}

class CreateResponse {
    @NotNull
    @NotBlank
    String id;
}

@interface NotNull {
}

@interface NotBlank {
}
