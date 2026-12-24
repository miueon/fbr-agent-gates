import java.math.BigDecimal;

public class ExceptionBranchReturnPositive {
    String first(String id) {
        return firstValue(id) + second(id).signum() + third(id).ordinal() + fourth(id).length();
    }

    private String firstValue(String id) {
        try {
            return Lookup.describe(id);
        } catch (EntryNotFoundException e) {
            return "missing";
        }
    }

    private BigDecimal second(String id) {
        try {
            return Lookup.price(id);
        } catch (PricingUnavailableException e) {
            return BigDecimal.ZERO;
        }
    }

    private Status third(String id) {
        try {
            return Lookup.status(id);
        } catch (EntryNotFoundException e) {
            return Status.UNKNOWN;
        }
    }

    private String fourth(String id) {
        try {
            return Lookup.describe(id);
        } catch (EntryNotFoundException e) {
            return DEFAULT_LABEL;
        }
    }
}
