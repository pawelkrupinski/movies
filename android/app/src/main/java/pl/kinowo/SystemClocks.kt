package pl.kinowo

import android.os.SystemClock
import java.time.Clock
import java.time.Instant
import java.time.ZoneId

/**
 * The platform's clocks, the ONE leaf that reads them (an `adapter` row of
 * `design-rules.tsv`): the composition roots hand [wall] or [elapsedRealtimeNanos] to whoever needs
 * the time, and everything else takes the value or the injected [Clock] — never the system's.
 */
object SystemClocks {
    /** Wall time in the device's CURRENT zone: unlike `Clock.systemDefaultZone()`, which keeps the zone it
     *  was made in, this follows a zone change while the app runs, as `LocalDate.now()` always did. */
    val wall: Clock = object : Clock() {
        override fun getZone(): ZoneId = ZoneId.systemDefault()
        override fun withZone(zone: ZoneId): Clock = fixedZone(this, zone)
        override fun instant(): Instant = Instant.now()
    }

    /** Monotonic time since boot, deep sleep included: an age is the difference of two of these. */
    fun elapsedRealtimeNanos(): Long = SystemClock.elapsedRealtimeNanos()

    private fun fixedZone(source: Clock, zone: ZoneId): Clock = object : Clock() {
        override fun getZone(): ZoneId = zone
        override fun withZone(zone: ZoneId): Clock = fixedZone(source, zone)
        override fun instant(): Instant = source.instant()
    }
}
