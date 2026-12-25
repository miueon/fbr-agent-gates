public class NoBlankLineBetweenEnumConstantsPositive {
    public enum ProbeStatus {
        ALPHA,

        BETA,
        // GAMMA comment
        GAMMA,

        @Deprecated
        DELTA
    }
}
