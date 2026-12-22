import java.util.concurrent.CompletableFuture;

public class NoRawJdkConcurrencyNegative {
    void compliant(Executor executor, CompletableFuture<String> external) {
        executor.submit("fetch-catalog", () -> external.thenApply(value -> value));
    }
}
