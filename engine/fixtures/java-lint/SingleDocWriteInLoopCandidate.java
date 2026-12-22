package com.example.demo.service;

import java.util.List;

public class SingleDocWriteInLoopCandidate {

    private final DemoCollection demoCollection = null;
    private final DemoRepository demoRepository = null;
    private final DemoClient client = null;
    private final DemoDatabase database = null;

    // Point lookup: the source is uniquely bounded by _id, so this is not a batch error.
    public void refreshPointLookup(String merchantId) {
        var rows = demoCollection.find(eq("_id", merchantId));
        rows.forEach(row -> demoCollection.replace(row));
    }

    // Transaction aggregate: each helper invocation owns an independent transaction.
    public void createTransactionalRows(List<Row> rows) {
        rows.forEach(row -> persistInTransaction(row));
    }

    private void persistInTransaction(Row row) {
        try (var transaction = database.beginTransaction()) {
            demoRepository.insert(row);
            transaction.commit();
        }
    }

    // Remote retry work: persistence is coupled to each remote response.
    public void captureRemoteAttempts(List<Row> rows) {
        for (Row row : rows) {
            client.fetch(row.id);
            demoCollection.replace(row);
        }
    }

    // Mixed read/upsert work: this needs a dedicated bulk-upsert design, not bulkReplace.
    public void upsertRows(List<Row> rows) {
        for (Row row : rows) {
            if (demoCollection.findOne(row.id) == null) {
                demoCollection.insert(row);
            } else {
                demoCollection.update(row);
            }
        }
    }

    // Workflow helper: persistence is coupled to another local side-effect helper.
    public void dispatchRows(List<Row> rows) {
        for (Row row : rows) {
            persistForDispatch(row);
            notifyRow(row);
        }
    }

    private void persistForDispatch(Row row) {
        demoCollection.replace(row);
    }

    private void notifyRow(Row row) {
    }

    private Object eq(String field, String value) {
        return value;
    }

    public static class Row {
        public String id;
    }

    public static class DemoCollection {
        public List<Row> find(Object filter) {
            return List.of();
        }

        public Object findOne(String id) {
            return null;
        }

        public void replace(Object row) {
        }

        public void insert(Object row) {
        }

        public void update(Object row) {
        }
    }

    public static class DemoRepository {
        public void insert(Object row) {
        }
    }

    public static class DemoClient {
        public void fetch(String id) {
        }
    }

    public static class DemoDatabase {
        public DemoTransaction beginTransaction() {
            return null;
        }
    }

    public static class DemoTransaction implements AutoCloseable {
        public void commit() {
        }

        @Override
        public void close() {
        }
    }
}
