package app.fixture;

public class NestedPrivateExceptionNegative {

    private static class HiddenFailure extends RuntimeException {
        HiddenFailure(String message) {
            super(message);
        }
    }
}
