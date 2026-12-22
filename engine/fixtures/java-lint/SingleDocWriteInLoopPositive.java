package com.example.demo.service;

import java.time.ZonedDateTime;
import java.util.List;

public class SingleDocWriteInLoopPositive {

    private final DemoCollection demoCollection = null;
    private final DemoRepository demoRepository = null;

    // Shape A: single-doc write directly inside a for loop
    public void syncRows(List<Row> rows, ZonedDateTime now) {
        for (Row row : rows) {
            demoCollection.replace(row);
        }
    }

    // Shape A: write inside a forEach lambda
    public void importRows(List<Row> rows) {
        rows.forEach(row -> demoCollection.insert(row));
    }

    // Shape A: write inside a while loop, repository receiver
    public void drainQueue(List<Row> pending) {
        int i = 0;
        while (i < pending.size()) {
            demoRepository.upsert(pending.get(i));
            i++;
        }
    }

    // Shape B: loop invokes per-row helper containing the write (single call hop)
    public void syncAll(List<Row> rows, ZonedDateTime now) {
        for (Row row : rows) {
            persistRow(row, now);
        }
    }

    private void persistRow(Row row, ZonedDateTime now) {
        demoCollection.replace(row);
    }

    // A catch that rethrows does not isolate the document and must still be flagged.
    public void retryAll(List<Row> rows) {
        for (Row row : rows) {
            persistAndPropagate(row);
        }
    }

    private void persistAndPropagate(Row row) {
        try {
            demoCollection.replace(row);
        } catch (Exception e) {
            throw new RuntimeException(e);
        }
    }

    public static class Row {
        public String id;
    }

    public static class DemoCollection {
        public void replace(Object row) {
        }

        public void insert(Object row) {
        }

        public void bulkReplace(List<Object> rows) {
        }
    }

    public static class DemoRepository {
        public void upsert(Object row) {
        }
    }
}
