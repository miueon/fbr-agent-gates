public class InjectFieldNameFromTypePositive {
    @Inject
    UserNotificationService notificationService;
}

class UserNotificationService {
}

@interface Inject {
}
