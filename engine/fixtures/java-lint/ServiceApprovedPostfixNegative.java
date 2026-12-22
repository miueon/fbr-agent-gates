package app.fixture.service;

public class CardFixtureClassifier {
    public static boolean isSponsored(String cardType) {
        return cardType.equals("sponsored");
    }
}
