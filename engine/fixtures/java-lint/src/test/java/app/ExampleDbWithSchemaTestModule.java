package app;

import core.framework.test.module.AbstractTestModule;

public class ExampleDbWithSchemaTestModule extends AbstractTestModule {
    @Override
    protected void initialize() {
        load(new ExampleServiceApp());
        initDB().createSchema();
    }
}
