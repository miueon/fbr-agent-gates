import core.framework.mongo.MongoCollection;

public class InjectFieldNameFromTypeNegative {
    @Inject
    ACHPaymentService achPaymentService;

    @Inject
    MongoCollection<EnvConfig> envConfigCollection;
}

class DistinctInstanceOwner {
    @Inject
    UserNotificationService existingUserNotificationService;

    @Inject
    UserNotificationService updatedUserNotificationService;
}

class ACHPaymentService {
}

class EnvConfig {
}

class UserNotificationService {
}

@interface Inject {
}
