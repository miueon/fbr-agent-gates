package app.fixture.service;

import core.framework.api.http.HTTPStatus;
import core.framework.api.web.service.ResponseStatus;

@ResponseStatus(HTTPStatus.BAD_GATEWAY)
public class ExceptionContractForeignNegative extends RuntimeException {
    public ExceptionContractForeignNegative(String message) {
        super(message);
    }
}
