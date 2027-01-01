package services.movies

import models.{Cinema, CinemaMovie, CinemaNetworks, Source, StoredMovieRecord}

import java.time.{Instant, LocalDateTime, ZoneOffset}

/** What each venue of a recorded corpus bills the next day, and what the day itself moves, for
 *  [[CountryConvergenceBehaviour]]'s next-day test. */
object NextDayListings {

  /** Each listing's showtimes from `cutoff` on; a listing whose showtimes all fall before it ends its run. One the
   *  venue billed with NO showtimes (a film page ahead of its dates) is billed the next day as it was: dropping it
   *  took its slot off a film whose listing had not changed (run 528: 'Kot prot' at Kino Parczew). */
  def of(today: Map[Cinema, Seq[CinemaMovie]], cutoff: LocalDateTime): Map[Cinema, Seq[CinemaMovie]] =
    today.map { case (c, fs) =>
      c -> fs.flatMap { cm =>
        val next = fromCutoff(cm, cutoff)
        Option.when(cm.showtimes.isEmpty || next.showtimes.nonEmpty)(next)
      }
    }

  def fromCutoff(cm: CinemaMovie, cutoff: LocalDateTime): CinemaMovie =
    cm.copy(showtimes = cm.showtimes.filterNot(_.dateTime.isBefore(cutoff)))

  /** A chain's network detail slot (`CinemaNetworks`), keyed by the bare network cinema or a showing of it. */
  def isNetworkSlot(source: Source): Boolean = source match {
    case models.CinemaShowing(c, _) => CinemaNetworks.all.contains(c)
    case c: Cinema                  => CinemaNetworks.all.contains(c)
    case _                          => false
  }

  /** The start of the year `nextDay` falls in, where it is still ahead of `now`: the year is an input of its own (the
   *  agreement fills from a film of this year or last, `AgreementStage.apply`), so a corpus taken across it is first
   *  settled there, or the year's takes read as the next day's churn. UTC's year, the one that stage reads. Verify
   *  scrape recording #139: the next day of 2026-12-31 left 'The Tasters (German language)' (2025) no current film. */
  def yearTurn(now: Instant, nextDay: Instant): Option[Instant] =
    Some(nextDay.atOffset(ZoneOffset.UTC).toLocalDate.withDayOfYear(1).atStartOfDay.toInstant(ZoneOffset.UTC)).filter(now.isBefore)

  /** `next` as the churn check holds it against `first`. A day passed, so the daily TMDB re-try asked again for every
   *  unmatched film and re-dated its miss: the WHEN of a no-match moves, what it searched must not. And a chain's
   *  network-level detail slot (`CinemaNetworks`: one film's detail for every branch) a record lacked on day one is the
   *  detail refresh coming due again, not churn: the next-day test exempts every non-venue slot from "did its listings
   *  change", so its arrival cannot count as a rewrite either. Run 528 (#193): a record vetoed off its TMDB film on day
   *  one carried no Cinema City slot, and day two's refresh wrote one. */
  def sameButForTheDay(first: StoredMovieRecord, next: StoredMovieRecord): Boolean = {
    def undated(r: StoredMovieRecord) = r.copy(record = r.record.copy(tmdbAttempt = r.record.tmdbAttempt.map(_.copy(at = Instant.EPOCH))))
    val known = next.copy(record = next.record.copy(data = next.record.data.filterNot { case (source, _) =>
      isNetworkSlot(source) && !first.record.data.contains(source) }))
    undated(known) == undated(first)
  }
}
