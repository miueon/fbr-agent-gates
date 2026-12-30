public class CoreContractResultWirePositive {
    @Property
    private Result<Error, Value> cachedLookup;

    @POST
    public Result<Error, Value> fetchValue(@QueryParam String id) {
        return cachedLookup;
    }
}

@interface Property {
}

@interface QueryParam {
}

@interface POST {
}

class Result<L, R> {
}

class Error {
}

class Value {
}
