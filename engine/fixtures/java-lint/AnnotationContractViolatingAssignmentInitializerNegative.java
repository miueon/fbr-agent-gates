import java.util.List;

public class AnnotationContractViolatingAssignmentInitializerNegative {
}

class DraftResponse {
    @NotNull
    @Size(min = 1)
    List<String> tags = List.of();
}

@interface NotNull {
}

@interface Size {
    int min();
}
