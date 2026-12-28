package app;

import core.framework.test.module.AbstractTestModule;

public class ExampleSiteTestModule extends AbstractTestModule {
    @Override
    protected void initialize() {
        load(new ExampleSiteApp());
        registerBean(ExampleRequest.class);
    }
}
