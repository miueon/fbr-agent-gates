public class CoreContractManualUnpackNegative {
    public boolean isSuccessful(Object payload) {
        return payload instanceof type.Result.Success<Error, Value>;
    }

    public String fold(type.Result<Error, Value> result) {
        return result.toString();
    }
}

class Result<L, R> {
    public static class Success<L, R> {
    }
}

class Error {
}

class Value {
}
