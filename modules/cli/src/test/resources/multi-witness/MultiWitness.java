// Test-only fixture for issue 013 (multiplicity): two while loops on one line
// with disjoint spans must both be retained in human and JSON output.
package sample;

public final class MultiWitness {

  private MultiWitness() {
  }

  public int countdown(int first, int second) {
    while (first > 0) { first = first - 1; } while (second > 0) { second = second - 1; }
    return first + second;
  }
}
