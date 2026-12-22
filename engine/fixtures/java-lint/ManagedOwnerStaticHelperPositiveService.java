import core.framework.db.Database;
import core.framework.inject.Inject;

public class ManagedOwnerStaticHelperPositiveService {
    @Inject
    Database database;

    public String loadSummary(String id) {
        return buildSummary(id);
    }

    private static String buildSummary(String id) {
        return "summary-" + id;
    }
}
