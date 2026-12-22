public class FullyQualifiedNamesPositive {
    java.util.List<String> ids() {
        var zoneOffset = java.time.ZoneOffset.UTC;
        return java.util.List.of(zoneOffset.getId());
    }

    boolean hasValue(String value) {
        return java.util.Objects.nonNull(value);
    }

    java.util.function.Predicate<String> predicate() {
        return java.util.Objects::nonNull;
    }
}
