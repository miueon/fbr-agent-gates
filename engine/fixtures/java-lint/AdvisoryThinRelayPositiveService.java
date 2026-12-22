package app.taste;

import core.framework.inject.Inject;
import core.framework.mongo.MongoCollection;

public class AdvisoryThinRelayPositiveService {
    @Inject
    MongoCollection<Object> sessionCollection;

    public Object get(String id) {
        return sessionCollection.get(id);
    }
}
