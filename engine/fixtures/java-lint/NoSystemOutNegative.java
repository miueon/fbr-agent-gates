public class NoSystemOutNegative {
    private static final LoggerLike logger = new LoggerLike();

    void show() {
        logger.println("hello");
    }

    static final class LoggerLike {
        void println(String message) {
            String.valueOf(message);
        }
    }
}
