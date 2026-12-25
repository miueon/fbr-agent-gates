public class NoBlankLineBetweenEnumConstantsNegative {
    public enum ProbeState {

        ALPHA,
        @Deprecated
        BETA,

    }
}
