package app.probe.domain.collection;

import core.framework.mongo.Collection;

@Collection(name = "probe_entities")
public class NoCollectionInDomainCollectionNegative {
    public String id;
}
