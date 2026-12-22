import java.util.List;

public class AnnotationContractViolatingAssignmentSizePositive {
    void assignEmptyList() {
        var request = new ImportRequest();
        request.locationIds = List.of();
    }
}

class ImportRequest {
    @Size(min = 1)
    List<String> locationIds;
}

@interface Size {
    int min();
}
