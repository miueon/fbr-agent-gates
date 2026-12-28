public class BuilderConverterClassShapeNegative {
    static class GetThingResponseBuilder {
        private String name;

        static GetThingResponseBuilder builder() {
            return new GetThingResponseBuilder();
        }

        GetThingResponseBuilder withName(String name) {
            this.name = name;
            return this;
        }

        String build() {
            return name;
        }
    }

    static class ThingConverter {
        private ThingConverter() {
        }

        static String convert(String name) {
            return name.trim();
        }
    }

    static abstract class BaseThingBuilder {
        static String build(String name) {
            return name;
        }
    }
}
