import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.Executors;

public class NoRawJdkConcurrencyPositive {
    void drift() {
        CompletableFuture.supplyAsync(() -> "value");
        List<String> items = List.of("a");
        items.parallelStream().count();
        new Thread(() -> items.size()).start();
        Executors.newFixedThreadPool(2);
        Gatherers.mapConcurrent(4, item -> item);
    }
}
