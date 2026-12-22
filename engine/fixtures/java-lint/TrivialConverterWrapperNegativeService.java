public class TrivialConverterWrapperNegativeService {
    private FooView fooView(Foo foo) {
        return FooConverter.view(new Foo(foo.value().trim()));
    }
}

record Foo(String value) {}

record FooView(String value) {}

class FooConverter {
    static FooView view(Foo foo) {
        return new FooView(foo.value());
    }
}
