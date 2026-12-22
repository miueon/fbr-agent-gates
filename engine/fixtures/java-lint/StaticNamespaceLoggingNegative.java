import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class StaticNamespaceLoggingNegative {
    private static final Logger LOGGER = LoggerFactory.getLogger(StaticNamespaceLoggingNegative.class);

    public static String convert(String raw) {
        LOGGER.info("convert raw={}", raw);
        return raw.trim();
    }
}
