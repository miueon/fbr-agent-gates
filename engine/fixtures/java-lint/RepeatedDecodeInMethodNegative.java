public class RepeatedDecodeInMethodNegative {
    int resolve(String payload, String other) throws Exception {
        return acrossMethods(payload) + reassignedBetween(payload) + distinctArguments(payload, other) + distinctTypes(payload)
            + distinctReceivers(payload) + unrelatedCalls(payload);
    }

    private int acrossMethods(String payload) {
        CatalogView view = JSON.fromJSON(CatalogView.class, payload);
        return view.entries().size() + countKeywords(payload);
    }

    private int countKeywords(String payload) {
        CatalogView view = JSON.fromJSON(CatalogView.class, payload);
        return view.keywords().size();
    }

    private int reassignedBetween(String payload) {
        CatalogView first = JSON.fromJSON(CatalogView.class, payload);
        payload = CatalogView.compact(payload);
        CatalogView second = JSON.fromJSON(CatalogView.class, payload);
        return first.entries().size() + second.entries().size();
    }

    private int distinctArguments(String left, String right) {
        CatalogView first = JSON.fromJSON(CatalogView.class, left);
        CatalogView second = JSON.fromJSON(CatalogView.class, right);
        return first.entries().size() + second.entries().size();
    }

    private int distinctTypes(String payload) {
        CatalogView view = JSON.fromJSON(CatalogView.class, payload);
        Policy policy = JSON.fromJSON(Policy.class, payload);
        return view.entries().size() + policy.rules().size();
    }

    private int distinctReceivers(String payload) throws Exception {
        CatalogView view = JSON.fromJSON(CatalogView.class, payload);
        Policy policy = mapper.readValue(payload, Policy.class);
        return view.entries().size() + policy.rules().size();
    }

    private int unrelatedCalls(String payload) {
        int a = payload.length();
        int b = payload.length();
        return a + b;
    }
}
