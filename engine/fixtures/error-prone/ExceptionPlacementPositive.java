package app.fixture;

import core.framework.api.http.HTTPStatus;
import core.framework.api.web.service.ResponseStatus;
import core.framework.log.ErrorCode;

@ResponseStatus(HTTPStatus.BAD_REQUEST)
public class ExceptionPlacementPositive extends RuntimeException implements ErrorCode {
    private final String errorCode;

    public ExceptionPlacementPositive(String errorCode, String message) {
        super(message);
        this.errorCode = errorCode;
    }

    @Override
    public String errorCode() {
        return errorCode;
    }
}
