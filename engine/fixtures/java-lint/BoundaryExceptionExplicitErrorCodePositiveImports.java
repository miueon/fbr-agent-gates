import core.framework.web.exception.BadRequestException;
import core.framework.web.exception.NotFoundException;

public class BoundaryExceptionExplicitErrorCodePositiveImports {
    public String label(String id) {
        if (id == null) {
            throw new BadRequestException("id is required");
        }
        if (lookup(id) == null) {
            throw new NotFoundException("entry not found");
        }
        return id;
    }

    private String lookup(String id) {
        return id;
    }
}
