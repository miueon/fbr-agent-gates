import java.util.List;

/**
 * Mention java.util.List in Javadoc without using it as code.
 */
public class FullyQualifiedNamesLiteralMentionNegative {
    String description() {
        return "java.util.List is only mentioned in this string";
    }

    List<String> names() {
        return List.of("value");
    }
}
