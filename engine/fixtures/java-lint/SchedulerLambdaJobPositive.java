import java.time.Duration;

public class SchedulerLambdaJobPositive {
    public void register() {
        schedule().fixedRate("cleanup", ctx -> cleanup(), Duration.ofMinutes(5));
        schedule().dailyAt("nightly", this::cleanupJob, java.time.LocalTime.of(4, 0, 0));
    }

    private void cleanup() {
    }

    private void cleanupJob(core.framework.scheduler.JobContext context) {
    }
}
