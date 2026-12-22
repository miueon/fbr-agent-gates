package app.fixture.service.crawl.model;

public class CrawlFixtureResult {
    public String placeId;
    public int rating;

    public String summary() {
        return placeId + ":" + rating;
    }
}
