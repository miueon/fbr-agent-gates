package app.fixture.service;

import core.framework.db.Database;
import core.framework.inject.Inject;

public class ReportGenerator {
    @Inject
    Database database;

    public String render(String reportId) {
        return reportId;
    }
}

class ServiceBoundCaptureStore {
    private final String container;

    public ServiceBoundCaptureStore() {
        this.container = "container";
    }

    public String container() {
        return container;
    }
}
