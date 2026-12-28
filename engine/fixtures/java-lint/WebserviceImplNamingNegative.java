public class WebserviceImplNamingNegative {
    static class BOUserWebServiceImpl implements BOUserWebService {
    }

    static abstract class BaseUserWebService implements BOUserWebService {
    }

    static class MultiUserWebService implements BOUserWebService, ReportWebService {
    }
}

interface BOUserWebService {
}

interface ReportWebService {
}
