public class PreferCollectionUtilNullEmptyCheckNearMissNegative {
    boolean empty(String value, boolean includeBlank) {
        return value == null || value.isEmpty() || includeBlank;
    }
}
