public class NoMaxValueBatchLimitNegative {
    private static final int BATCH_SIZE = 1000;

    void run(PaginationQuery query, int pageSize) {
        query.limit(pageSize);
    }

    enum Weight {
        SORT_WEIGHT(Integer.MAX_VALUE);

        Weight(int weight) {
        }
    }
}

class PaginationQuery {
    void limit(Integer limit) {
    }
}
