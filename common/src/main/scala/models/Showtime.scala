package models

import tools.LibraryEquality.given

import java.nio.charset.StandardCharsets.UTF_8
import java.time.LocalDateTime
import scala.compiletime.asMatchable

/**
 * One screening: when, where to book it, which room, which format.
 *
 * A CASE CLASS IN ALL BUT NAME — `apply`, structural equality and the case-class `toString`
 * all behave as one's would, `copy` too but for the URL, which [[withBookingUrl]] replaces —
 * written by hand for how it holds its booking URL.
 * As a scraper or a decode builds it, the URL is whole. Once [[withUrlPrefix]] has split it,
 * it is a prefix shared with the rest of its row plus the UTF-8 bytes after it: a cinema's
 * booking URLs differ only in their last few characters, and web-us holds a corpus of them
 * (New York alone ~50k), so a String and a `Some` each were ~70% of what a showtime cost its
 * heap. Split, New York's cost ~44 bytes instead of ~150 (measured 2026-10-03). Two showtimes
 * are equal by the URL they spell, however each holds it.
 *
 * The persisted shapes are unchanged: `ShowtimeCodec` (BSON) and `ShowtimeJson` write the
 * fields the case class's macros wrote.
 */
final class Showtime private (
  val dateTime: LocalDateTime,
  // The prefix an `Array[Byte]` `urlRest` follows, a shared instance; empty, and never read, otherwise.
  private val urlPrefix: String,
  // An `Option[String]`: the whole URL as given, `None` when there is none. An `Array[Byte]`: the UTF-8 of the URL after
  // `urlPrefix`. A `Showtime.AwaitingRowPrefix`: a remainder decoded before its row's prefix was read (never outlives the decode).
  private val urlRest: Option[String] | Array[Byte] | Showtime.AwaitingRowPrefix,
  val room: Option[String],
  // Format tokens, e.g. List("2D","NAP","ATMOS") or List("IMAX","2D"). Empty when unknown.
  // Stored token-wise (not as "2D/NAP/ATMOS") so different cinemas' separators
  // (Helios "/", Cinema City " ") don't leak into deduplication logic.
  val format: List[String]
) extends Product with Serializable derives CanEqual {

  def bookingUrl: Option[String] = urlRest match {
    case whole: Option[String @unchecked] => whole
    case rest: Array[Byte]                => Some(urlPrefix + new String(rest, UTF_8))
    case _: Showtime.AwaitingRowPrefix    => None
  }

  /** The shared prefix the URL is held split at — `None` while it is held whole. */
  def urlSplitPrefix: Option[String] = urlRest match {
    case _: Array[Byte] => Some(urlPrefix)
    case _              => None
  }

  /** This showtime with its URL held split at `prefix` — kept by reference, so pass a shared
   *  instance — or itself when it has no URL that starts with it. */
  def withUrlPrefix(prefix: String): Showtime = urlRest match {
    case _: Array[Byte] if urlPrefix eq prefix   => this
    case rest: Array[Byte] if urlPrefix == prefix => new Showtime(dateTime, prefix, rest, room, format)
    case _ => bookingUrl match {
      case Some(url) if url.startsWith(prefix) =>
        new Showtime(dateTime, prefix, url.substring(prefix.length).getBytes(UTF_8), room, format)
      case _ => this
    }
  }

  /** Decoded from a row whose `bookingUrlPrefix` had not been read yet: its URL is a remainder
   *  with no prefix, which [[withRowPrefix]] completes. Never outlives the decode. */
  def awaitsRowPrefix: Boolean = urlRest match {
    case _: Showtime.AwaitingRowPrefix => true
    case _                             => false
  }

  /** A showtime that [[awaitsRowPrefix]] with its row's prefix put in front of its remainder —
   *  or with no URL at all when the row stored none, rather than a remainder posing as a URL.
   *  Any other showtime as it is. */
  def withRowPrefix(prefix: Option[String]): Showtime = urlRest match {
    case awaiting: Showtime.AwaitingRowPrefix =>
      prefix.fold(new Showtime(dateTime, "", None, room, format))(new Showtime(dateTime, _, awaiting.rest, room, format))
    case _ => this
  }

  /** Is this showtime still worth showing at `now`? True until [[Showtime.Grace]]
   *  past its start, so a film whose screening just began still lists for a short
   *  window rather than vanishing mid-session. The single rule the web's
   *  `toSchedules` filters list views by and the worker's source-films gauge
   *  counts by — keeping the two apples-to-apples (no drift on the grace edge). */
  def isUpcoming(now: LocalDateTime): Boolean = dateTime.isAfter(now.minus(Showtime.Grace))

  /** As a case class's `copy` of every field but the URL, which it keeps as it is held, split or
   *  whole, rather than spelling it out and holding it whole again ([[withBookingUrl]] replaces it). */
  def copy(dateTime: LocalDateTime = dateTime, room: Option[String] = room, format: List[String] = format): Showtime =
    new Showtime(dateTime, urlPrefix, urlRest, room, format)

  /** This showtime booked at `bookingUrl` instead, held whole. */
  def withBookingUrl(bookingUrl: Option[String]): Showtime = Showtime(dateTime, bookingUrl, room, format)

  override def equals(other: Any): Boolean = other.asMatchable match {
    case that: Showtime =>
      (this eq that) ||
        (dateTime == that.dateTime && sameUrl(that) && room == that.room && format == that.format)
    case _ => false
  }

  private def sameUrl(that: Showtime): Boolean = (urlRest, that.urlRest) match {
    case (a: Array[Byte], b: Array[Byte]) if urlPrefix eq that.urlPrefix   => java.util.Arrays.equals(a, b)
    case (a: Option[String @unchecked], b: Option[String @unchecked])     => a == b
    case (a: Showtime.AwaitingRowPrefix, b: Showtime.AwaitingRowPrefix)   => java.util.Arrays.equals(a.rest, b.rest)
    case (_: Showtime.AwaitingRowPrefix, _) | (_, _: Showtime.AwaitingRowPrefix) => false
    case _                                                                 => bookingUrl == that.bookingUrl
  }

  override def hashCode: Int =
    31 * (31 * (31 * dateTime.hashCode + urlHash) + room.hashCode) + format.hashCode

  /** The URL's `String.hashCode`, whichever way it is held — without spelling it out when
   *  its remainder is ASCII, as a booking URL's is. */
  private def urlHash: Int = urlRest match {
    case rest: Array[Byte] if rest.forall(_ >= 0) =>
      var h = urlPrefix.hashCode
      var i = 0
      while i < rest.length do { h = 31 * h + rest(i); i += 1 }
      h
    case _ => bookingUrl.fold(0)(_.hashCode)
  }

  override def toString: String = scala.runtime.ScalaRunTime._toString(this)

  override def canEqual(that: Any): Boolean = that.asMatchable match { case _: Showtime => true; case _ => false }
  override def productArity: Int           = 4
  override def productPrefix: String       = "Showtime"
  override def productElement(n: Int): Any = n match {
    case 0 => dateTime
    case 1 => bookingUrl
    case 2 => room
    case 3 => format
    case _ => throw new IndexOutOfBoundsException(n.toString)
  }
  override def productElementName(n: Int): String = n match {
    case 0 => "dateTime"
    case 1 => "bookingUrl"
    case 2 => "room"
    case 3 => "format"
    case _ => throw new IndexOutOfBoundsException(n.toString)
  }
}

object Showtime {
  import java.time.Duration

  def apply(dateTime: LocalDateTime, bookingUrl: Option[String], room: Option[String] = None,
            format: List[String] = Nil): Showtime =
    new Showtime(dateTime, "", bookingUrl, room, format)

  /** The showtime a page states by a date, a time and a booking link: none unless it states both the day and the time. */
  def at(date: Option[java.time.LocalDate], time: Option[java.time.LocalTime], bookingUrl: Option[String]): Option[Showtime] =
    for  d <- date; t <- time  yield Showtime(d.atTime(t), bookingUrl)

  /** A showtime as a row stores it: its URL split at `prefix`, the row's `bookingUrlPrefix`, with
   *  `rest` after it. No `prefix` — the row's not read yet — leaves it [[Showtime.awaitsRowPrefix]]. */
  def stored(dateTime: LocalDateTime, prefix: Option[String], rest: String, room: Option[String], format: List[String]): Showtime =
    prefix.fold(new Showtime(dateTime, "", AwaitingRowPrefix(rest.getBytes(UTF_8)), room, format))(
      new Showtime(dateTime, _, rest.getBytes(UTF_8), room, format))

  /** The UTF-8 of a booking URL's remainder decoded before its row's prefix was read: [[Showtime.withRowPrefix]] completes it. */
  final class AwaitingRowPrefix private[Showtime] (private[Showtime] val rest: Array[Byte]) extends Serializable

  /** How long after a showtime starts it still counts as "upcoming" — a screening
   *  that began up to 30 min ago is still listed/counted, then drops. */
  val Grace: Duration = Duration.ofMinutes(30)

  /** The prefix every booking URL of `slots` shares — or empty when fewer than two have
   *  one, where a shared prefix would save nothing. */
  def commonUrlPrefix(slots: Iterable[Showtime]): String = {
    val urls  = slots.iterator.flatMap(_.bookingUrl)
    val first = if urls.hasNext then urls.next() else ""
    if !urls.hasNext then ""
    else first.substring(0, wholeCharacters(first, urls.foldLeft(first.length)(sharedLength(first, _, _))))
  }

  /** How many leading characters `url` shares with `first`, at most `limit`. */
  private def sharedLength(first: String, limit: Int, url: String): Int = {
    val bound = math.min(limit, url.length)
    var i = 0
    while i < bound && first.charAt(i) == url.charAt(i) do i += 1
    i
  }

  /** `length`, or one less when that would cut `text` between the two halves of a surrogate pair: each half
   *  would be written on its own, and UTF-8 spells a lone half as '?'. */
  private def wholeCharacters(text: String, length: Int): Int =
    if length > 0 && Character.isHighSurrogate(text.charAt(length - 1)) then length - 1 else length
}
