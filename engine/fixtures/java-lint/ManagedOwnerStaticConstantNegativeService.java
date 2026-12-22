import core.framework.db.Database;
import core.framework.inject.Inject;
import java.time.Duration;

public class ManagedOwnerStaticConstantNegativeService {
    private static final Duration IDLE_RELEASE = Duration.ofMinutes(3);
    private static final int MAX_ATTEMPTS = 3;

    @Inject
    Database database;

    public Duration idleRelease() {
        return IDLE_RELEASE;
    }

    public int maxAttempts() {
        return MAX_ATTEMPTS;
    }
}
