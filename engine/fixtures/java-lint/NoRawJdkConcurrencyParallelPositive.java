import java.util.List;
import java.util.Spliterator;
import java.util.stream.Stream;
import java.util.stream.StreamSupport;

public class NoRawJdkConcurrencyParallelPositive {
    long total(Spliterator<String> spliterator) {
        return parallelPipeline() + streamSupportParallel(spliterator) + staticStreamParallel();
    }

    private long parallelPipeline() {
        List<String> items = List.of("a", "b", "c");
        return items.stream().parallel().filter(item -> item.length() == 1).count();
    }

    private long streamSupportParallel(Spliterator<String> spliterator) {
        return StreamSupport.stream(spliterator, true).count();
    }

    private long staticStreamParallel() {
        return Stream.of("a", "b").parallel().count();
    }
}
