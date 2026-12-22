package app.fixture.service;

import core.framework.api.web.service.PathParam;
import util.NullUtils;

public class MethodLevelDefaultAndPathParamGuardPositive {
    static class Strings {
        static boolean isBlank(String value) {
            return value == null || value.trim().isEmpty();
        }
    }
    // Rule 1 (a): NullUtils.orElse on request.field
    public void searchWithDirectFieldDefault(SearchOrderRequest request) {
        int skip = NullUtils.orElse(request.skip, 0);
    }

    // Rule 1 (b): NullUtils.orElse on request with lambda
    public void searchWithLambdaDefault(SearchOrderRequest request) {
        String region = NullUtils.orElse(request, r -> r.regionCode, "US");
    }

    // Rule 1 (c): Ternary coalescing with non-null literal fallback
    public void searchWithTernaryDefault(SearchOrderRequest request) {
        int pageSize = request.pageSize != null ? request.pageSize : 20;
        boolean unreplied = request.unrepliedOnly == null ? Boolean.FALSE : request.unrepliedOnly;
    }

    // Rule 2 (a): @PathParam parameter with blank/null throw guard
    public void getById(@PathParam("id") String id) {
        if (Strings.isBlank(id)) {
            throw new IllegalArgumentException("id must not be blank");
        }
        if (id == null) {
            throw new IllegalArgumentException("id must not be null");
        }
    }

    // Rule 2 (b): Layer-scoped unannotated public service method String parameter
    public void updateLocation(String locationId, SearchOrderRequest request) {
        if (Strings.isBlank(locationId)) {
            throw new IllegalArgumentException("locationId must not be blank");
        }
        if (locationId == null || Strings.isBlank(locationId)) {
            throw new IllegalArgumentException("locationId required");
        }
    }

    // Rule 2 (b): visibility-agnostic — private helper String parameter fires too (no public qualifier in the spec)
    private void privateCheck(String locationId) {
        if (Strings.isBlank(locationId)) {
            throw new IllegalArgumentException("locationId must not be blank");
        }
    }
}

class SearchOrderRequest {
    public Integer skip;
    public String regionCode;
    public Integer pageSize;
    public Boolean unrepliedOnly;
}

