package integration

import java.time.LocalDateTime

/** A showing some days from today, on the hour: what a store or projection that drops past showtimes still keeps. */
object UpcomingShowing {
  def in(days: Int, hour: Int = 20): LocalDateTime =
    LocalDateTime.now().plusDays(days.toLong).withHour(hour).withMinute(0).withSecond(0).withNano(0)
}
