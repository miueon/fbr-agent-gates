public class LoggerShapePositive {
    private static final Logger LOGGER = LoggerFactory.getLogger(LoggerShapePositive.class);
    private final Logger auditLogger = LoggerFactory.getLogger(LoggerShapePositive.class);
    private final Logger logger = LoggerFactory.getLogger(SomeOtherService.class);
}
