import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.function.Function;
import java.util.stream.Collectors;

public class ContainerTypePostfixNamingPositive {
    void validate() {
        Map<String, String> existingRepliesMap = existingRepliesByReviewId(List.of("review-1"));
        Map<String, Product> productMap = products().stream()
            .collect(Collectors.toMap(product -> product.id, Function.identity()));
        Map<String, String> existingLocationById = Map.of();
        Optional<String> selectedLocationIdOpt = Optional.empty();
        if (selectedLocationIdOpt.isPresent()) {
            existingRepliesMap.size();
            productMap.size();
            existingLocationById.size();
        }
    }

    private Map<String, String> existingRepliesByReviewId(List<String> reviewIds) {
        return Map.of();
    }

    private List<Product> products() {
        return List.of(new Product("product-1"));
    }

    static class Product {
        final String id;

        Product(String id) {
            this.id = id;
        }
    }
}
