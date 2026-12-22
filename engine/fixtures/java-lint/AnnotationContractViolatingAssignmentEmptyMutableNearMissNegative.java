import java.util.ArrayList;
import java.util.List;

public class AnnotationContractViolatingAssignmentEmptyMutableNearMissNegative {
    void assignMutableEmptyList() {
        var request = new ImportRequest();
        request.locationIds = new ArrayList<>();
    }
}

class ImportRequest {
    @Size(min = 1)
    List<String> locationIds;
}

@interface Size {
    int min();
}
