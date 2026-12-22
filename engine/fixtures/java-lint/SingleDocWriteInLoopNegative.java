package com.example.demo.service;

import java.time.ZonedDateTime;
import java.util.List;

public class SingleDocWriteInLoopNegative {

    private final DemoCollection demoCollection = null;

    // Clean: one guarded batch operation for the whole loop result
    public void syncRows(List<Row> rows, ZonedDateTime now) {
        if (rows.isEmpty()) return;
        demoCollection.bulkReplace(rows.stream().map(row -> toRow(row, now)).toList());
    }

    // Clean: per-document isolation via try-with-catch inside the loop (snapshot pattern)
    public void snapshotAll(List<Row> rows, ZonedDateTime now) {
        for (Row row : rows) {
            snapshotSafely(row, now);
        }
    }

    private void snapshotSafely(Row row, ZonedDateTime now) {
        try {
            demoCollection.replace(toSnapshot(row, now));
        } catch (Exception e) {
            // per-doc isolation: one bad document must not abort the batch
        }
    }

    // Clean: caller-owned per-document isolation also prevents a helper-hop warning.
    public void snapshotAllWithCallerIsolation(List<Row> rows, ZonedDateTime now) {
        for (Row row : rows) {
            try {
                persistSnapshot(row, now);
            } catch (Exception e) {
                // one bad document must not abort the batch
            }
        }
    }

    private void persistSnapshot(Row row, ZonedDateTime now) {
        demoCollection.replace(toSnapshot(row, now));
    }

    // Clean: single document write outside any loop (the document IS the unit)
    public void upsertOne(Row row, ZonedDateTime now) {
        demoCollection.replace(toRow(row, now));
    }

    // Clean: per-item loop doing distinct remote work, no same-collection persist
    public void notifyEach(List<Row> rows) {
        for (Row row : rows) {
            sendRemote(row.id);
        }
    }

    private void sendRemote(String id) {
    }

    private Object toRow(Row row, ZonedDateTime now) {
        return row;
    }

    private Object toSnapshot(Row row, ZonedDateTime now) {
        return row;
    }

    public static class Row {
        public String id;
    }

    public static class DemoCollection {
        public void replace(Object row) {
        }

        public void bulkReplace(List<Object> rows) {
        }
    }
}
