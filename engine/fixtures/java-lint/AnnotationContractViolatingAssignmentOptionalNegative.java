public class AnnotationContractViolatingAssignmentOptionalNegative {
    void assignNull() {
        var entity = new BrandWebsiteDraft();
        entity.importStatus = null;
    }
}

@Collection(name = "brand_website_drafts")
class BrandWebsiteDraft {
    Status importStatus;

    enum Status {
        INIT
    }
}

@interface Collection {
    String name();
}
