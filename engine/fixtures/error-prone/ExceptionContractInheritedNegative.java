package app.fixture.exception.nested;

import core.framework.api.http.HTTPStatus;
import core.framework.api.web.service.ResponseStatus;
import core.framework.log.ErrorCode;

public class ExceptionContractInheritedNegative extends InheritedOwnedBase {
    public ExceptionContractInheritedNegative(String message) {
        super(message);
    }
}

@ResponseStatus(HTTPStatus.BAD_REQUEST)
class InheritedOwnedBase extends RuntimeException implements ErrorCode {
    InheritedOwnedBase(String message) {
        super(message);
    }

    @Override
    public String errorCode() {
        return "FIXTURE_ERROR";
    }
}
