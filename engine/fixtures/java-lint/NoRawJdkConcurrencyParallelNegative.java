import java.util.List;
import java.util.Spliterator;
import java.util.concurrent.CompletableFuture;
import java.util.stream.StreamSupport;

public class NoRawJdkConcurrencyParallelNegative {
    long total(Spliterator<String> spliterator, Executor executor, CompletableFuture<Long> external, ParallelismPolicy policy) {
        return sequential(spliterator) + sequentialPipeline() + submitted(executor, external) + (policy.parallel() ? 1 : 0);
    }

    private long sequential(Spliterator<String> spliterator) {
        return StreamSupport.stream(spliterator, false).count();
    }

    private long sequentialPipeline() {
        List<String> items = List.of("a", "b", "c");
        return items.stream().filter(item -> item.length() == 1).count();
    }

    private long submitted(Executor executor, CompletableFuture<Long> external) {
        return executor.submit("count-items", () -> external.thenApply(value -> value + 1)).get();
    }
}
