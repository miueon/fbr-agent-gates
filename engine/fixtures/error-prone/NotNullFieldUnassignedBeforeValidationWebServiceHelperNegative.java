import core.framework.api.validate.NotNull;
import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

// Negative: @NotNull fields are assigned inside a private same-class helper that receives the
// response local as an argument. The checker follows the argument into the helper, maps it to the
// callee parameter, and counts the param.field assignments, so no field is reported unassigned.
public class NotNullFieldUnassignedBeforeValidationWebServiceHelperNegative {
    public static class Response {
        @NotNull
        public String id;
        @NotNull
        public String requiredField;
    }

    @GET
    @Path("/items/:id")
    public Response get(@PathParam("id") String id) {
        var response = new Response();
        fillResponse(response, id);
        return response;
    }

    private void fillResponse(Response response, String id) {
        response.id = id;
        response.requiredField = "v1";
    }
}
