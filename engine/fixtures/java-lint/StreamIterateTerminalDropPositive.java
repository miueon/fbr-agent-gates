import java.util.List;
import java.util.stream.Gatherers;
import java.util.stream.Stream;

public class StreamIterateTerminalDropPositive {
    long sum() {
        return sumOfPowers() + folded() + chainedBeforeReduce();
    }

    private long sumOfPowers() {
        return Stream.iterate(1, n -> n <= 100, n -> n * 2).reduce(0, Integer::sum);
    }

    private long folded() {
        return Stream.iterate(1, n -> n <= 100, n -> n * 2).collect(Gatherers.fold(0L, (acc, n) -> acc + n));
    }

    private long chainedBeforeReduce() {
        return Stream.iterate(1, n -> n < 64, n -> n + 1).map(n -> n * 2L).reduce(0L, Long::sum);
    }
}
