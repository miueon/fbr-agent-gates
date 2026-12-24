public class CatchReturnNullDedupPositive {
    public String resolve(String id) {
        try {
            return CatalogEntry.from(id).name();
        } catch (IllegalArgumentException e) {
            return null;
        }
    }
}
