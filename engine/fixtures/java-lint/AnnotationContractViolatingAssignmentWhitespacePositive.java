public class AnnotationContractViolatingAssignmentWhitespacePositive {
    void assignWhitespace() {
        var entity = new BrandWebsite();
        entity.createdBy = "   ";
    }
}

@Table(name = "brand_websites")
class BrandWebsite {
    @NotNull
    @NotBlank
    String createdBy;
}

@interface Table {
    String name();
}

@interface NotNull {
}

@interface NotBlank {
}
