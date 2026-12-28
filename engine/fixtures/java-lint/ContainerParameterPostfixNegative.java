import java.util.List;
import java.util.Map;

public class ContainerParameterPostfixNegative {
    void byList(List<String> reviewIds) {
    }

    void byMap(Map<String, String> tenantIdMap) {
    }
}

interface SearchBarWebService {
    void search(@QueryParam("tag") List<String> tag);
}

@interface QueryParam {
    String value();
}
