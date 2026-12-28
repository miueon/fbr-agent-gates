public class BoundaryExceptionExplicitErrorCodeNegative {
    public String label(String id) {
        if (id == null) {
            throw new BadRequestException("id is required", "ID_REQUIRED");
        }
        if (lookup(id) == null) {
            throw new NotFoundException("entry not found", "ENTRY_NOT_FOUND", new IllegalStateException("missing"));
        }
        throw new UnauthorizedException("not authenticated");
    }

    private String lookup(String id) {
        return id;
    }
}
