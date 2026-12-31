import java.time.Duration;

public class SchedulerLambdaJobPositive {
    public void register() {
        schedule().fixedRate("cleanup", ctx -> cleanup(), Duration.ofMinutes(5));
        schedule().dailyAt("nightly", this::cleanupJob, java.time.LocalTime.of(4, 0));
        schedule().hourlyAt("hourly", new CleanupJob() {}, Duration.ofHours(1));
        ptTimeSchedule().fixedRate("cleanup-pt", ctx -> cleanup(), Duration.ofMinutes(10));
        ptTimeSchedule().dailyAt("nightly-pt", this::cleanupJob, java.time.LocalTime.of(5, 0));
        ptTimeSchedule().weeklyAt("weekly-pt", new CleanupJob() {}, java.time.DayOfWeek.MONDAY, java.time.LocalTime.of(6, 0));
    }

    private void cleanup() {
    }

    private void cleanupJob(core.framework.scheduler.JobContext context) {
    }
}
