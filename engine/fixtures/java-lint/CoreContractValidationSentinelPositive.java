public class CoreContractValidationSentinelPositive {
    public String mergeChecked(Result<Error, Value> first, Result<Error, Value> second) {
        return first.map2(second != null ? "present" : null, (left, right) -> left.toString());
    }

    public String mergeThree(Result<Error, Value> first, Result<Error, Value> second, Result<Error, Value> third) {
        return first.map3(second != null ? "present" : null, third, (left, middle, right) -> left.toString());
    }
}

class Result<L, R> {
    public <X, Y> Y map2(X other, java.util.function.BiFunction<L, X, Y> combine) {
        return null;
    }

    public <X, Y> Y map3(X second, X third, java.util.function.Function3<L, X, X, Y> combine) {
        return null;
    }
}

interface Function3<A, B, C, D> {
    D apply(A first, B second, C third);
}

class Error {
}

class Value {
}
