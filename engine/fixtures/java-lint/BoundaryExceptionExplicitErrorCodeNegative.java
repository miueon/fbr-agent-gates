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

    public String foreign(String id) {
        if (id == null) {
            throw new NotFoundException("foreign entry missing");
        }
        throw new ConflictException("foreign conflict");
    }

    private String lookup(String id) {
        return id;
    }

    static final class ConflictException extends RuntimeException {
        ConflictException(String message) {
            super(message);
        }
    }
}

class NotFoundException extends RuntimeException {
    NotFoundException(String message) {
        super(message);
    }
}
