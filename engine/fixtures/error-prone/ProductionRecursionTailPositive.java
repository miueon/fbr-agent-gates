import java.util.List;

public class ProductionRecursionTailPositive {
    int total(List<Integer> values) {
        return accumulate(values, 0, 0);
    }

    private int accumulate(List<Integer> values, int index, int accumulated) {
        if (index == values.size()) {
            return accumulated;
        }
        return this.accumulate(values, index + 1, accumulated + values.get(index));
    }
}
