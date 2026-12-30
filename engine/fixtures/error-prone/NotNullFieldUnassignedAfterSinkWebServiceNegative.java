import core.framework.api.validate.NotNull;
import core.framework.api.web.service.GET;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;

// Paired controls for inline objects and earlier unknown helpers (issue 039 C3/C5). The inline
// local `new Response()` returned directly from the response sink keeps firing at line 27 (C3
// control, true at baseline and must not regress), while a same-assignment-shape site routed
// through an unresolved helper BEFORE the field assignments stays silent at line 36: an earlier
// unresolved helper may assign the remaining fields, so coverage cannot be proven and the rule
// stays conservative (C5 control: the repair must not delete unknown-escape handling).
// attachExtra is deliberately package-private so it is an unresolved helper to the checker,
// which only traces private same-class callees.
public class NotNullFieldUnassignedAfterSinkWebServiceNegative {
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
        return response;                          // sink line 36: must stay silent (C5 control)
    }

    Response attachExtra(Response response) {
        return response;
    }
}
