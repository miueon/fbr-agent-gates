package app.fixture.exception;

import core.framework.api.http.HTTPStatus;
import core.framework.api.web.service.ResponseStatus;
import core.framework.log.ErrorCode;

@ResponseStatus(HTTPStatus.NOT_FOUND)
public class ExceptionContractNegative extends RuntimeException implements ErrorCode {
    private final String errorCode;

    public ExceptionContractNegative(String errorCode, String message) {
        super(message);
        this.errorCode = errorCode;
    }

    @Override
    public String errorCode() {
        return errorCode;
    }
}
