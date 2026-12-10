package integration

import java.time.{Clock, LocalDateTime}

/** A showing some days after `clock`'s today, on the hour: what a store or projection on that clock still keeps as upcoming. */
object UpcomingShowing {
  def in(clock: Clock, days: Int, hour: Int = 20): LocalDateTime =
    LocalDateTime.now(clock).plusDays(days.toLong).withHour(hour).withMinute(0).withSecond(0).withNano(0)
}
