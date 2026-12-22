@Path("/ajax/account/list")
public class ListAccountAJAXResponse {
}

interface AccountAJAXWebService {
    @Path("/ajax/account/list")
    ListAccountAJAXResponse listAccount();
}

@interface Path {
    String value();
}
