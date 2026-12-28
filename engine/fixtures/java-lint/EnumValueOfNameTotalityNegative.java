public class EnumValueOfNameTotalityNegative {
    static PromotionView toView(PromotionType source) {
        return PromotionView.valueOf(source.name());
    }

    static PromotionView explicit(PromotionType source) {
        return switch (source) {
            case STANDARD -> PromotionView.STANDARD;
            case PREMIUM -> PromotionView.PREMIUM;
            case LEGACY -> PromotionView.LEGACY;
        };
    }
}

enum PromotionType {
    STANDARD,
    PREMIUM,
    LEGACY
}

enum PromotionView {
    STANDARD,
    PREMIUM,
    LEGACY,
    TRIAL
}
