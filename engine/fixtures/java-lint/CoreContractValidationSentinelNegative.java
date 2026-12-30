public class CoreContractValidationSentinelNegative {
    public String mergeBoth(Result<Error, Value> first, Result<Error, Value> second) {
        return first.map2(checkValid(second), (left, right) -> left.toString() + right.toString());
    }

    private Result<Error, Value> checkValid(Result<Error, Value> candidate) {
        return candidate;
    }
}

class Result<L, R> {
    public <X, Y> Y map2(X other, java.util.function.BiFunction<L, X, Y> combine) {
        return null;
    }
}

class Error {
}

class Value {
}
