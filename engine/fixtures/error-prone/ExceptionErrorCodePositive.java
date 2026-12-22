package app.fixture.exception;

import core.framework.api.http.HTTPStatus;
import core.framework.api.web.service.ResponseStatus;

@ResponseStatus(HTTPStatus.CONFLICT)
public class ExceptionErrorCodePositive extends RuntimeException {
    public ExceptionErrorCodePositive(String message) {
        super(message);
    }
}
