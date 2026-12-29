public class BoundaryExceptionExplicitErrorCodePositive {
    public String label(String id) {
        if (id == null) {
            throw new core.framework.web.exception.BadRequestException("id is required");
        }
        if (lookup(id) == null) {
            throw new core.framework.web.exception.NotFoundException("entry not found");
        }
        throw new core.framework.web.exception.ConflictException("conflict");
    }

    private String lookup(String id) {
        return id;
    }
}
