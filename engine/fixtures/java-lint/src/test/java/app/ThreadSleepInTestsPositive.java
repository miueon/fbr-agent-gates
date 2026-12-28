package app;

import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.LockSupport;

public class ThreadSleepInTestsPositive {
    public void awaitsWithLatchIsAllowed() throws Exception {
        assertTrue(latch.await(5, TimeUnit.SECONDS));
        LockSupport.parkNanos(1000L);
    }

    public void sleepsBeforeAssert() throws Exception {
        Thread.sleep(50);
        assertTrue(queueIsEmpty());
    }

    private boolean queueIsEmpty() {
        return true;
    }
}
