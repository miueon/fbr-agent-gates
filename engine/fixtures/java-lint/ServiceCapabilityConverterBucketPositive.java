package app.fixture.service.converter;

public class PointRankConverter {
    public static int toRankPoints(String rank) {
        return Integer.parseInt(rank) * 10;
    }
}
