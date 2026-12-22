public class FixtureBindModule {
    public FixtureBindModule() {
        bind(BindTargetStaticMethodPositive.class);
        bind(ServiceBoundCaptureStore.class, new ServiceBoundCaptureStore());
    }
}
