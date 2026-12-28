public class BuilderConverterClassShapePositive {
    static class StatelessThingBuilder {
        static String build(String name) {
            return name;
        }
    }

    static class StatefulThingConverter {
        private String prefix;

        String convert(String name) {
            return prefix + name;
        }
    }

    static class InjectedThingConverter {
        @Inject
        private ThingService thingService;

        static String convert(String name) {
            return name;
        }
    }
}

class ThingService {
}
