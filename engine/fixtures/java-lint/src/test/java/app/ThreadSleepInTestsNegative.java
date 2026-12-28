package app;

public class ThreadSleepInTestsNegative {
    public void raceIndexUpdate() throws Exception {
        Thread.sleep(20);
        assertTrue(queueIsEmpty());
    }

    public void deliberateRaceWindow() throws Exception {
        Thread.sleep(20);
        assertTrue(queueIsEmpty());
    }

    private boolean queueIsEmpty() {
        return true;
    }
}
