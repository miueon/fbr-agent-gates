import java.time.Duration;

public class SchedulerLambdaJobNegative {
    private final Rescheduler rescheduleService = new Rescheduler();

    public void register() {
        schedule().fixedRate("cleanup", bind(SessionCleanupJob.class), Duration.ofMinutes(5));
        var job = bind(CreateOrganicRankingTasksJob.class);
        schedule().weeklyAt("weekly", job, java.time.DayOfWeek.TUESDAY, java.time.LocalTime.of(7, 0));
        ptTimeSchedule().dailyAt("create-first", bind(FirstJob.class), java.time.LocalTime.of(11, 0));
        var ptJob = bind(SecondJob.class);
        ptTimeSchedule().hourlyAt("hourly-pt", ptJob, Duration.ofHours(2));
        rescheduleService.trigger("nightly", () -> cleanup());
    }

    private void cleanup() {
    }

    static class Rescheduler {
        void trigger(String name, Runnable job) {
        }
    }
}
