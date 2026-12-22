package app.fixture.service;

import app.fixture.service.crawl.model.CapabilityOwnedObservation;
import core.framework.db.Database;
import core.framework.inject.Inject;

public class ObservationFeedService {
    @Inject
    Database database;

    public CapabilitySharedObservation latest(String placeId) {
        return new CapabilitySharedObservation(placeId, feedRating(placeId));
    }

    public CapabilityOwnedObservation ownedLatest(String placeId) {
        return new CapabilityOwnedObservation(placeId, feedRating(placeId));
    }

    private int feedRating(String placeId) {
        return placeId.hashCode() % 5;
    }
}
