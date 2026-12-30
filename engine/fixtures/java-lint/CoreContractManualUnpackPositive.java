public class CoreContractManualUnpackPositive {
    public String extract(Object payload) {
        if (payload instanceof type.Result.Success<Error, Value> success) {
            return success.value().toString();
        }
        return "empty";
    }

    public List<Error> collectProblems(Object payload) {
        if (payload instanceof type.Validation.Invalid<Error> invalid) {
            return invalid.errors().toString();
        }
        return "none";
    }
}

class Result<L, R> {
    public static class Success<L, R> {
        public R value() {
            return null;
        }
    }
}

class Validation<L> {
    public static class Invalid<L> {
        public List<Error> errors() {
            return List.of();
        }
    }
}

class Error {
}

class Value {
}
