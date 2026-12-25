package models

/** Whether a read of a stored or archived film brings its showtimes, or leaves them unread: a slots-only row (the read
 *  model's prune, a by-id read for the cards) or a listing without its days (the identity model's archive read) never
 *  pays for the screenings it would throw away. */
enum ShowtimeReading derives CanEqual {
  case Included, Skipped
}
