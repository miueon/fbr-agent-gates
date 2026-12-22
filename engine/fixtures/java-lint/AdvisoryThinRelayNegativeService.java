package app.taste;

import core.framework.inject.Inject;

import java.util.Optional;

public class AdvisoryThinRelayNegativeService {
    @Inject
    SessionRepository sessionRepository;

    public Optional<Object> findOptional(String id) {
        return sessionRepository.get(id).stream().findFirst();
    }
}
