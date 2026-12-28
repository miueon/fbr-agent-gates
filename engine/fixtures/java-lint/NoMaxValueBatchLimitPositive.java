public class NoMaxValueBatchLimitPositive {
    private static final int BATCH_LIMIT = Integer.MAX_VALUE;

    void run(PaginationQuery query) {
        query.limit(Integer.MAX_VALUE);
    }
}

class PaginationQuery {
    void limit(Integer limit) {
    }
}
