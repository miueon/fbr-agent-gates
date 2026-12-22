// candidate caller for NoRedundantNullabilityPublicOpenNegative: this call cannot be semantically verified
// against the helper declaration, so the helper parameter stays NotProven in the fixture module
public class ProvenanceOpenUnresolvedCaller {
    static String callOpen(MissingResultCarrier carrier) {
        return MissingHelperOwner.provenanceOpenHelper(carrier.executionStatus);
    }
}
