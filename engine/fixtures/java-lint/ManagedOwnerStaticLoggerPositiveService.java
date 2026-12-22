import core.framework.db.Database;
import core.framework.inject.Inject;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class ManagedOwnerStaticLoggerPositiveService {
    @Inject
    Database database;

    private static final Logger logger = LoggerFactory.getLogger(ManagedOwnerStaticLoggerPositiveService.class);

    public String load(String id) {
        logger.info("load id={}", id);
        return id;
    }
}
