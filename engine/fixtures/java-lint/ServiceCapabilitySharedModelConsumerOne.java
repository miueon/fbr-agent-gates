package app.fixture.service;

import app.fixture.service.crawl.model.CapabilityOwnedObservation;
import core.framework.db.Database;
import core.framework.inject.Inject;

public class ObservationCaptureService {
    @Inject
    Database database;

    public CapabilitySharedObservation capture(String placeId) {
        return new CapabilitySharedObservation(placeId, observedRating(placeId));
    }

    public CapabilityLocalSnapshot snapshot(String placeId) {
        return new CapabilityLocalSnapshot(placeId, observedRating(placeId));
    }

    public CapabilityOwnedObservation ownedView(String placeId) {
        return new CapabilityOwnedObservation(placeId, observedRating(placeId));
    }

    private int observedRating(String placeId) {
        return placeId.length();
    }
}
