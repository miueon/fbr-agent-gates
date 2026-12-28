public class NoNullSkipLimitPositive {
    void run(PaginationQuery query) {
        query.skip(null);
        query.limit(null);
    }
}

class PaginationQuery {
    void skip(Integer skip) {
    }

    void limit(Integer limit) {
    }
}
