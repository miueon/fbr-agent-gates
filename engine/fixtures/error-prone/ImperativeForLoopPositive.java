import java.util.List;

public class ImperativeForLoopPositive {
    int totalBefore(List<Integer> values) {
        int total = 0;
        for (int index = 0; index < values.size(); index = index + 1) {
            total = total + values.get(index);
        }
        return total;
    }

    int countEven(List<Integer> values) {
        int evens = 0;
        for (int index = 0; index < values.size(); index = index + 1) {
            if (values.get(index) % 2 == 0) evens = evens + 1;
        }
        return evens;
    }

    int lastIndexOf(List<String> values, String sought) {
        for (int index = values.size() - 1; index >= 0; index = index - 1) {
            if (values.get(index).equals(sought)) return index;
        }
        return -1;
    }

    int countGrades(List<Integer> scores) {
        int failures = 0;
        int skipped = 0;
        for (int index = 0; index < scores.size(); index = index + 1) {
            if (scores.get(index) >= 50) {
                failures = failures + 1;
            } else {
                skipped = skipped + 1;
            }
        }
        return failures + skipped;
    }
}
