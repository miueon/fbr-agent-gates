public class BoundaryExceptionExplicitErrorCodePositive {
    public String label(String id) {
        if (id == null) {
            throw new BadRequestException("id is required");
        }
        if (lookup(id) == null) {
            throw new NotFoundException("entry not found");
        }
        throw new ConflictException("conflict");
    }

    private String lookup(String id) {
        return id;
    }
}
