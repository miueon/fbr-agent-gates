public class EnumValueOfNameTotalityPositive {
    static PromotionView toView(PromotionType source) {
        return PromotionView.valueOf(source.name());
    }
}

enum PromotionType {
    STANDARD,
    PREMIUM,
    LEGACY
}

enum PromotionView {
    STANDARD,
    PREMIUM
}
