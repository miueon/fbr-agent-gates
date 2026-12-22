import core.framework.api.validate.NotNull;
import core.framework.api.web.service.GET;
import core.framework.api.web.service.POST;
import core.framework.api.web.service.Path;
import core.framework.api.web.service.PathParam;
import core.framework.kafka.MessagePublisher;

// Positive: webservice-handler methods (those overriding an @GET/@POST interface method) serialize the
// response through ResponseBeanWriter which validates, so returning a response with an unassigned
// @NotNull field fires. Outbound webservice-client request beans are validated through RequestBeanWriter,
// so passing one with an unassigned @NotNull field fires too.
public class NotNullFieldUnassignedBeforeValidationWebServicePositive {
    public static class Response {
        @NotNull
        public String id;
        @NotNull
        public String requiredField;
    }

    public static class Request {
        @NotNull
        public String tenantId;
        @NotNull
        public String requiredField;
    }

    public interface Client {
        @POST
        @Path("/items")
        void create(Request request);
    }

    private final Client client = null;
    private final MessagePublisher<Response> publisher = null;

    @GET
    @Path("/items/:id")
    public Response get(@PathParam("id") String id) {
        var response = new Response();
        response.id = id;
        return response;                          // requiredField unassigned -> FIRE (response boundary)
    }

    private void fireClientRequest(String tenantId) {
        var request = new Request();
        request.tenantId = tenantId;
        client.create(request);                   // requiredField unassigned -> FIRE (outbound request boundary)
    }
}
