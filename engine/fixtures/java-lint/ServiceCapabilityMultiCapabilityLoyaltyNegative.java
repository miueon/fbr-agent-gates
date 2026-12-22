package app.fixture.service.loyalty;

public class LoyaltyStampCalculator {
    public static int stamps(int amountCents) {
        return amountCents / 100;
    }
}
