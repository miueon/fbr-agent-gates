package app.fixture;

import app.fixture.exception.ExceptionContractNegative;

public class PaymentDeclined extends ExceptionContractNegative {
    public PaymentDeclined(String message) {
        super("PAYMENT_DECLINED", message);
    }
}
