import java.util.List;
import java.util.function.IntUnaryOperator;

public class ProductionRecursionNearMissNegative {
    private final int base;

    ProductionRecursionNearMissNegative() {
        this(0);
    }

    ProductionRecursionNearMissNegative(int base) {
        this.base = base;
    }

    int add(int delta) {
        return add(delta, base);
    }

    int add(int delta, int offset) {
        return delta + offset;
    }

    IntUnaryOperator operator() {
        return this::add;
    }

    List<Node> leaf() {
        return new Node(0).children();
    }

    static final class Node {
        private final int value;

        Node(int value) {
            this.value = value;
        }

        List<Node> children() {
            return List.of();
        }
    }
}
