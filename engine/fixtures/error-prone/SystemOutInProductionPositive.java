public class SystemOutInProductionPositive {
    void announce(String message) {
        System.out.println(message);
    }

    void warn(String message) {
        System.err.println(message);
    }

    void progress(String message) {
        System.out.print(message);
    }

    void fatal(String message) {
        System.err.print(message);
    }
}
