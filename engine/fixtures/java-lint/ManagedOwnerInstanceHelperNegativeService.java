import core.framework.db.Database;
import core.framework.inject.Inject;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class ManagedOwnerInstanceHelperNegativeService {
    @Inject
    Database database;

    private final Logger logger = LoggerFactory.getLogger(ManagedOwnerInstanceHelperNegativeService.class);

    public String loadSummary(String id) {
        logger.info("load summary id={}", id);
        return buildSummary(id);
    }

    private String buildSummary(String id) {
        String prefix = "summary";
        return prefix + "-" + id;
    }
}
