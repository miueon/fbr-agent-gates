import java.time.Duration;

public class SchedulerLambdaJobNegative {
    public void register() {
        schedule().fixedRate("cleanup", bind(SessionCleanupJob.class), Duration.ofMinutes(5));
        var job = bind(CreateOrganicRankingTasksJob.class);
        ptTimeSchedule().dailyAt("create-first", job, java.time.LocalTime.of(11, 0));
    }

    private Object ptTimeSchedule() {
        return schedule();
    }
}
