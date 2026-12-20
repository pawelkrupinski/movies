package pl.kinowo

/**
 * Reads [read] now and then every 200 ms, at most 50 more times, until [settled] accepts the value; returns the last
 * value read, settled or not, for the caller to assert on. The wait for an Activity's self-triggered recreate, which
 * the instrumentation cannot be told about.
 */
fun <T> pollUntil(read: () -> T, settled: (T) -> Boolean): T {
    var value = read()
    var tries = 0
    while (!settled(value) && tries < 50) {
        Thread.sleep(200)
        value = read()
        tries++
    }
    return value
}
