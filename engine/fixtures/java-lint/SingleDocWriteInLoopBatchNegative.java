package com.example.demo.service;

import java.util.List;

public class SingleDocWriteInLoopBatchNegative {

    private final BatchDemoDatabase database = null;
    private final BatchDemoRepository demoRepository = null;

    public void archiveRows(List<Row> rows) {
        if (rows.isEmpty()) return;
        List<Object[]> params = rows.stream().map(row -> new Object[]{row.status, row.id}).toList();
        database.batchExecute("UPDATE orders_archive SET archived = ? WHERE order_id = ?", params);
    }

    public void saveRows(List<Row> rows) {
        if (rows.isEmpty()) return;
        demoRepository.batchUpsert(rows);
    }

    public static class Row {
        public String id;
        public String status;
    }

    public static class BatchDemoRepository {
        public void batchUpsert(List<Row> rows) {
        }
    }

    public static class BatchDemoDatabase {
        public int[] batchExecute(String sql, List<Object[]> params) {
            return new int[0];
        }
    }
}
