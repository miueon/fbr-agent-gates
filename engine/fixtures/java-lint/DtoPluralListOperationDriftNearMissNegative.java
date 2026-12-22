@Path("/ajax/accounts/get")
public class AccountsAJAXResponse {
}

interface AccountAJAXWebService {
    @Path("/ajax/accounts/get")
    AccountsAJAXResponse getAccounts();
}

@interface Path {
    String value();
}
