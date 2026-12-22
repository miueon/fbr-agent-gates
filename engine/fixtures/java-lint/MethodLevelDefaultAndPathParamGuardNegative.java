package app.fixture.service;

import core.framework.api.web.service.PathParam;
import util.NullUtils;

public class MethodLevelDefaultAndPathParamGuardNegative {
    static class Strings {
        static boolean isBlank(String value) {
            return value == null || value.trim().isEmpty();
        }
    }

    // Discriminator 1: Boolean normalization via Boolean.TRUE.equals (not a default fallback)
    public void searchWithBooleanEquals(SearchOrderRequest request) {
        if (Boolean.TRUE.equals(request.unrepliedOnly)) {
            // filter logic
        }
    }

    // Discriminator 2: Optional-filter branching whose default is null
    public String searchWithNullDefault(SearchOrderRequest request) {
        String filter = request.metric == null ? null : eq(request.metric);
        String filter2 = request.metric != null ? eq(request.metric) : null;
        return filter != null ? filter : filter2;
    }

    // Discriminator 3: Field access on non-Request receivers (domain object / local)
    public void processOrder(Order order) {
        String status = order.status != null ? order.status : "PENDING";
        String status2 = NullUtils.orElse(order.status, "PENDING");
    }

    // Discriminator 4: Direct field validation (annotation-owned validation territory, not path param guard)
    public void validateRequestFields(String locationId, SearchOrderRequest request) {
        if (Strings.isBlank(request.query)) {
            throw new IllegalArgumentException("query must not be blank");
        }
    }

    // Discriminator 6: Non-throwing if check on path param
    public void safeCheck(@PathParam("id") String id) {
        if (Strings.isBlank(id)) {
            return;
        }
    }

    // Discriminator 7: NullUtils.orElseNull (null lift, not default fallback)
    public void nullLift(SearchOrderRequest request) {
        String query = NullUtils.orElseNull(request, r -> r.query);
    }

    private String eq(String value) {
        return "eq:" + value;
    }
}

class SearchOrderRequest {
    public Boolean unrepliedOnly;
    public String metric;
    public String query;
}

class Order {
    public String status;
}

