package app.probe.domain.inner;

import core.framework.mongo.Collection;

@Collection(name = "probe_entities")
public class NoCollectionInInnerPackagePositive {
    public String id;
}
