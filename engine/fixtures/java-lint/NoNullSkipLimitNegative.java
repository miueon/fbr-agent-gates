public class NoNullSkipLimitNegative {
    void run(PaginationQuery query, Integer pageSize, Integer offset) {
        if (pageSize != null) {
            query.limit(pageSize);
        }
        if (offset != null) {
            query.skip(offset);
        }
    }
}

class PaginationQuery {
    void skip(Integer skip) {
    }

    void limit(Integer limit) {
    }
}
