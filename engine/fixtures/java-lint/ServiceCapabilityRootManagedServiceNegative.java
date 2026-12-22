package app.fixture.service;

import core.framework.db.Database;
import core.framework.inject.Inject;

public class ReportScheduleService {
    @Inject
    Database database;

    public String schedule(String reportId) {
        return reportId;
    }
}
