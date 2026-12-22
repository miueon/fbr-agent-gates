public class TransactionCommitRequiredNearMissNegative {
    private final Database database = new Database();

    void save() {
        try (var scope = database.beginReadScope()) {
            persist();
            closeWithHelper(scope);
        }
    }

    private void persist() {
    }

    private void closeWithHelper(ReadScope scope) {
        scope.markHandled();
    }
}

class Database {
    ReadScope beginReadScope() {
        return new ReadScope();
    }
}

class ReadScope implements AutoCloseable {
    void markHandled() {
    }

    @Override
    public void close() {
    }
}
