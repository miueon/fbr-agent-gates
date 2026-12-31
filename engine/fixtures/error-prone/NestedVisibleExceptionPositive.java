package app.fixture.exceptions;

public class NestedVisibleExceptionPositive {

    static class VisibleFailure extends RuntimeException {
        VisibleFailure(String message) {
            super(message);
        }
    }
}
