public class CoreContractResultWireNegative {
    private Result<Error, Value> internalLookup;

    public Result<Error, Value> computeValue() {
        return internalLookup;
    }
}

class Result<L, R> {
}

class Error {
}

class Value {
}
