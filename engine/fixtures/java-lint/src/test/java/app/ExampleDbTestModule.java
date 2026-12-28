package app;

import core.framework.test.module.AbstractTestModule;

public class ExampleDbTestModule extends AbstractTestModule {
    @Override
    protected void initialize() {
        load(new ExampleServiceApp());
        initDB().repository(ExampleEntity.class);
    }
}
