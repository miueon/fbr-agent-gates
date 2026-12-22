package app.fixture.service.helper;

public class FeedAssemblyHelper {
    public static String assemble(String feedId, int pageCount) {
        return feedId + ":" + pageCount;
    }
}
