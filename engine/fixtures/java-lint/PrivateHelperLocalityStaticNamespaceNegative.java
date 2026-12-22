public class PriceFormatter {
    public static String subtotal(String priceText) {
        return normalizePrice(priceText);
    }

    public static String total(String priceText, String countText) {
        return normalizePrice(priceText) + " x " + countText.trim();
    }

    private static String normalizePrice(String priceText) {
        return priceText.trim();
    }
}
