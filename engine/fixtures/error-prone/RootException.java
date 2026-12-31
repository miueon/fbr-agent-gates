package exception;

import core.framework.log.ErrorCode;

public class RootException extends RuntimeException implements ErrorCode {
    public RootException(String message) {
        super(message);
    }

    @Override
    public String errorCode() {
        return "ROOT_ERROR";
    }
}
