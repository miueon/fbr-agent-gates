import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;

public class ContainerTypePostfixNamingNegative {
    private List<String> locationIds = List.of();
    private Map<String, String> tenantIdMap = Map.of();
    private Map<String, String> tenantIdPaymentMethodMap = Map.of();

    void validate() {
        Map<String, String> existingRepliesReviewIdMap = existingRepliesByReviewId(List.of("review-1"));
        Map<String, List<Location>> locationsByAccountIdMap = locations().stream()
            .collect(Collectors.groupingBy(location -> location.accountId));
        Map<String, Authorization> authsByAccountIdMap = authsByAccountId(List.of("account-1"));
        Optional<String> selectedLocationIdOpt = Optional.empty();
        Set<String> people = Set.of();
        if (selectedLocationIdOpt.isPresent()) {
            locationIds.size();
            tenantIdMap.size();
            tenantIdPaymentMethodMap.size();
            existingRepliesReviewIdMap.size();
            locationsByAccountIdMap.size();
            authsByAccountIdMap.size();
            people.size();
        }
    }

    private Map<String, String> existingRepliesByReviewId(List<String> reviewIds) {
        return Map.of();
    }

    private List<Location> locations() {
        return List.of(new Location("account-1"));
    }

    private Map<String, Authorization> authsByAccountId(List<String> accountIds) {
        return accountIds.stream()
            .collect(Collectors.toMap(Function.identity(), Authorization::new));
    }

    static class Location {
        final String accountId;

        Location(String accountId) {
            this.accountId = accountId;
        }
    }

    static class Authorization {
        final String accountId;

        Authorization(String accountId) {
            this.accountId = accountId;
        }
    }
}
