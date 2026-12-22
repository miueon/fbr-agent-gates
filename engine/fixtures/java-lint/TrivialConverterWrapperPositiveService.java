public class TrivialConverterWrapperPositiveService {
    private FooView fooView(Foo foo) {
        return FooConverter.view(foo);
    }
}

record Foo(String value) {}

record FooView(String value) {}

class FooConverter {
    static FooView view(Foo foo) {
        return new FooView(foo.value());
    }
}
