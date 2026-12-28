public class TransactionBeginTryWithResourcesNegative {
    private final Database database = new Database();

    void save() {
        try (var tx = database.beginTransaction()) {
            persist();
            tx.commit();
        }
    }

    private void persist() {
    }
}

class Database {
    Transaction beginTransaction() {
        return new Transaction();
    }
}

class Transaction implements AutoCloseable {
    void commit() {
    }

    @Override
    public void close() {
    }
}
