package app.fixture.service;

import core.framework.db.Database;
import core.framework.inject.Inject;

public class ScheduleSummaryService {
    @Inject
    Database database;

    public String summarize(String scheduleId) {
        return new SummaryWindow(scheduleId).render();
    }

    record SummaryWindow(String hour) {
        String render() {
            return "window-" + hour;
        }
    }
}
