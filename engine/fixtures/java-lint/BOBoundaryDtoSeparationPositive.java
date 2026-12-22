public interface BOBoundaryDtoSeparationPositiveWebService {
    AccountResponse load(AccountRequest request);
}

interface AccountBoundaryWebService {
    BOAccountResponse load(BOAccountRequest request);
}

class AccountRequest {
}

class AccountResponse {
}

class BOAccountRequest {
}

class BOAccountResponse {
}
