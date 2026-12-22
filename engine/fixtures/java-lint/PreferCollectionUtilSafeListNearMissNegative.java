import java.util.List;

public class PreferCollectionUtilSafeListNearMissNegative {
    List<String> values(List<String> ids) {
        return ids == null ? List.of() : ids.stream().map(String::trim).toList();
    }
}
