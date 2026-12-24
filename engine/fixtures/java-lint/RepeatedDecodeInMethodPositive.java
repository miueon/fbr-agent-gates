public class RepeatedDecodeInMethodPositive {
    int interpret(String payload) throws Exception {
        return twice(payload) + viaReadValue(payload) + nestedDecodeOfSameRoot(payload);
    }

    private int twice(String payload) {
        CatalogView first = JSON.fromJSON(CatalogView.class, payload);
        CatalogView second = JSON.fromJSON(CatalogView.class, payload);
        return first.entries().size() + second.entries().size();
    }

    private int viaReadValue(String payload) throws Exception {
        Policy policy = mapper.readValue(payload, Policy.class);
        Policy again = mapper.readValue(payload, Policy.class);
        return policy.rules().size() + again.rules().size();
    }

    int nestedDecodeOfSameRoot(String payload) {
        int direct = JSON.fromJSON(CatalogView.class, payload).entries().size();
        int nested = JSON.fromJSON(CatalogView.class, payload).keywords().size();
        return direct + nested;
    }
}
