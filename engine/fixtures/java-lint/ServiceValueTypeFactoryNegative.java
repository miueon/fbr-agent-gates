package app.fixture.service;

public class PointValue {
    private final double latitude;

    private PointValue(double latitude) {
        this.latitude = latitude;
    }

    public static PointValue of(double latitude) {
        return new PointValue(latitude);
    }

    public static PointValue parseCoordinate(String text) {
        return new PointValue(Double.parseDouble(text));
    }

    public double latitude() {
        return latitude;
    }
}
