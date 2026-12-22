@Path("/ajax/accounts/list")
public class ListAccountsAJAXResponse {
}

interface AccountAJAXWebService {
    @Path("/ajax/accounts/list")
    ListAccountsAJAXResponse listAccounts();
}

@interface Path {
    String value();
}
