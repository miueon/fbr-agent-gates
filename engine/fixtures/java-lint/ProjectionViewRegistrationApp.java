class ProjectionViewRegistrationApp {
    void initialize() {
        db().view(RegisteredProjectionView.class);
    }

    private ProjectionDatabase db() {
        return new ProjectionDatabase();
    }
}

class ProjectionDatabase {
    void view(Class viewClass) {
    }
}
