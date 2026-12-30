import core.framework.api.validate.NotNull;
import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

// R5 plus C3 control (issue 039). The inline local returned from the response sink keeps
// firing at line 25 (C3 control, true at baseline and must not regress), while a site routed
// through an unresolved helper BEFORE the sink stays silent at line 34: an earlier unresolved
// helper may assign the remaining fields, so coverage cannot be proven (R5/C5).
// attachExtra is deliberately package-private so it is an unresolved helper to the checker,
// which only traces private same-class callees.
public class NotNullFieldUnassignedUnresolvedBeforeSinkNegative {
    public static class Response {
        @NotNull
        public String id;
        @NotNull
        public String requiredField;
    }

    @GET
    @Path("/inline/:id")
    public Response inlineObjectAtSinkFires(@PathParam("id") String id) {
        var response = new Response();
        response.id = id;
        return response;                          // local new + partial assignment -> FIRE (C3 control)
    }

    @GET
    @Path("/helper/:id")
    public Response earlierUnknownHelperStaysSilent(@PathParam("id") String id) {
        var response = new Response();
        attachExtra(response);                    // unresolved helper before the sink: unknown escape -> NO fire (C5)
        response.id = id;
        return response;                          // sink line 34: must stay silent (C5 control)
    }

    Response attachExtra(Response response) {
        return response;
    }
}
