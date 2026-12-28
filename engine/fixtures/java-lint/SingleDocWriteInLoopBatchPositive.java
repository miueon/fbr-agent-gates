package com.example.demo.service;

import java.util.List;

public class SingleDocWriteInLoopBatchPositive {

    private final BatchDemoCollection demoCollection = null;
    private final BatchDemoRepository demoRepository = null;
    private final BatchDemoDatabase database = null;

    public void syncByMethodReference(List<Row> rows) {
        rows.forEach(demoCollection::replace);
    }

    public void archiveRows(List<Row> rows) {
        for (Row row : rows) {
            database.execute("UPDATE orders_archive SET archived = ? WHERE order_id = ?", row.status, row.id);
        }
    }

    public void refreshRows(List<Row> rows) {
        for (Row row : rows) {
            demoRepository.insert(row);
        }
    }

    public static class Row {
        public String id;
        public String status;
    }

    public static class BatchDemoCollection {
        public void replace(Object row) {
        }
    }

    public static class BatchDemoRepository {
        public void insert(Object row) {
        }
    }

    public static class BatchDemoDatabase {
        public int execute(String sql, Object... params) {
            return 1;
        }
    }
}
