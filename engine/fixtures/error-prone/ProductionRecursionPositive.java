public class ProductionRecursionPositive {
    int countDown(int value) {
        if (value <= 0) {
            return 0;
        }
        return 1 + countDown(value - 1);
    }
}
