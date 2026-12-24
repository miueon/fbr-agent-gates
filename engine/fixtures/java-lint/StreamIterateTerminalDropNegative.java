import java.util.List;
import java.util.function.Consumer;
import java.util.stream.Stream;

public class StreamIterateTerminalDropNegative {
    long total(Consumer<Integer> sink) {
        return twoArgIterate().size() + threeArgToList().size() + threeArgCount() + sinkCount(sink);
    }

    private List<Integer> twoArgIterate() {
        return Stream.iterate(1, n -> n + 1).limit(10).toList();
    }

    private List<Integer> threeArgToList() {
        return Stream.iterate(1, n -> n <= 10, n -> n + 1).toList();
    }

    private long sinkCount(Consumer<Integer> sink) {
        Stream.iterate(1, n -> n <= 10, n -> n + 1).forEach(sink::accept);
        return 1;
    }

    private long threeArgCount() {
        return Stream.iterate(1, n -> n <= 10, n -> n + 1).count();
    }
}
