package services.identity

import scala.collection.mutable

import models.ListingKey

/**
 * A REPLAY'S FLIPS: every listing's served take, recorded at each step of an incremental replay (each projection, each
 * apply), and the listings whose take flip-flops — what prod's regression watch counts as a listing flip
 * (`kinowo_identity_listing_flips`, infra's identity-regressions.py) and an end-state comparison cannot see, the replay
 * ending where it began (UK "The Stranger", 1429348 <-> 848791; PL "Ktoś całkiem obcy": a take written from one path,
 * overridden by a correction seconds later, then back). A listing FLIPS when its take
 *
 *  - goes back to a film it left (A -> B -> A),
 *  - moves to another film more than once (A -> B -> C), or
 *  - changes at a step where none of its deciding inputs changed: an interim take a pending correction overrides.
 *
 * The films a listing moves between are counted as prod's watch counts them, between DECIDED takes. A take served while an
 * answer it reads was PENDING ([[Served.pending]], [[TakeOutcome.Pending]]: a search unanswered, a record awaited, a page
 * unread) is provisional -- the decision on the inputs as they stand, its film or none -- and no take: the owner,
 * 2026-10-31 (identity-flips-structural step 6), "decide from the inputs as they stand, unanswered questions treated as
 * unknown", never a previous take substituted -- but for one trigger the owner since approved (2026-11-13): a cluster whose
 * listings stand still and whose take loses its film to questions an answer filed since opened is served its last settled
 * take, Pending, until its wait ends -- and since R1 (2026-12-04) no film found while answers are missing at all, and
 * since 2026-12-05 the same for a cluster listings joined, the newcomers included (`agreement.StandingTakes`). Either way the step is
 * provisional and no take here. How often a provisional take differs from the final one is measured
 * (IdentityDrift's pending tally), not failed. A first take of none is no film left, so it counts only where no input
 * moved it. A `none` with nothing pending is a take dropped and given back: A -> none -> A leaves A and goes back to it
 * (the review of 58ea51d22, 2026-10-30: counting every `none` alike left the check blind to a take dropping out and back
 * at any step where some answer was filed). A take going from provisional to decided on the same film is recorded too,
 * so A -> B (provisional) -> B (decided) -> A is the flip it is.
 *
 * Only changes are kept, so recording a step costs one look-up a listing.
 */
final class TakeFlips {
  import TakeFlips._

  private val steps   = mutable.ArrayBuffer.empty[String]
  private val last    = mutable.HashMap.empty[ListingKey, Seen]
  private val changes = mutable.HashMap.empty[ListingKey, Vector[Seen]]

  /** One step's served takes. `moved`: whether a listing's deciding inputs — its own scrape, its cluster, the answers
   *  filed, the rules — changed since the step before. A listing's first take is no change. */
  def record(step: String, served: IterableOnce[(ListingKey, Served)], moved: ListingKey => Boolean): Unit = {
    val at = steps.size
    steps += step
    served.iterator.foreach { case (key, now) =>
      last.get(key) match {
        case None                                           => last(key) = Seen(at, now, moved = true)
        case Some(before) if before.served.film != now.film || before.served.pending != now.pending =>
          val seen = Seen(at, now, moved(key))
          changes(key) = changes.getOrElse(key, Vector(before)) :+ seen
          last(key) = seen
        case Some(_)                                        => ()
      }
    }
  }

  /** How many steps were recorded. */
  def recorded: Int = steps.size

  /** Every listing that flipped, its takes in the order served. */
  def flips: Seq[Flip] =
    changes.iterator.flatMap { case (key, seen) =>
      val takes = seen.map(s => Taken(steps(s.step), s.served, s.moved))
      Option.when(Flip.reasons(takes).nonEmpty)(Flip(key, takes))
    }.toSeq.sortBy(_.key)(using ListingKey.ordering)

  /** R1, NO TEMPORARY WRONG RESOLVES (the owner, 2026-12-04; docs/design/resolver-answer-snapshot.md section 7): every
   *  film a listing was served, provisional or decided, that is not its `finalTake` (the full data's) and that answers
   *  alone took away -- the step it ended at moved no listing (`byAnswers`), or it never ended: a take made while data
   *  was missing that the full data does not make. A cluster's settled film standing while it waits ([[Served.standing]])
   *  is none: the owner, 2026-12-05, "keep current take for everyone including new one until it changes". A film the listings moving took away is the population's, not a gap's.
   *  No film is always allowed (the listing waits; a wait with no film does not end a provisional film's stretch), and the film served
   *  before it may stand again: each wrong stretch counts once. Each with the take served just before it. */
  def wrongTakes(finalTake: ListingKey => String, byAnswers: String => Boolean): Seq[Wrong] =
    last.iterator.flatMap { case (key, only) =>
      val takes = changes.getOrElse(key, Vector(only)).map(s => Taken(steps(s.step), s.served, s.moved))
      val films = takes.map(_.served.film)
      // a provisional film's stretch runs on through a wait with no film; a decided film's ends at its next take, a wait
      // included, its film standing or none: a listing arriving that reopens the cluster took it away (UK Nerve Centre's
      // "The Ladykillers": decided 2004's alone, the 1955 one once Keighley's "(1955)" listing joined it; DE Filmwelt
      // Grünstadt's "Titans": decided alone, put to wait with its film standing when Luxor Heidelberg's was admitted)
      def endOf(i: Int) =
        if (!takes(i).served.pending) Option.when(i + 1 < takes.size)(i + 1)
        else takes.indices.find(j => j > i && films(j) != films(i) && !(films(j) == NoFilm && takes(j).served.pending))
      def wrong(i: Int) = films(i) != NoFilm && !takes(i).served.standing && films(i) != finalTake(key) && !films.take(i).findLast(_ != NoFilm).contains(films(i)) &&
        endOf(i).forall(j => byAnswers(takes(j).step))
      takes.indices.iterator.filter(wrong).map(i => Wrong(key, takes.lift(i - 1), takes(i), finalTake(key)))
    }.toSeq.sortBy(_.key)(using ListingKey.ordering)

  /** THE IN-BETWEEN VALUES DO NOT CHANGE (the owner, 2026-12-04, with R1): while only answers come in -- a cold start's
   *  applies, the applies after a deploy, a filing -- a listing's served film changes AT MOST ONCE, from what it served
   *  before (the previous take, or none: nothing served yet) straight to the take the data settles on. A stretch starts
   *  at a step that moved listings (`byAnswers` false: a boot, a scrape), whose own change counts as that stretch's one.
   *  Every listing a stretch of which serves a film in between (none -> B -> A), goes back (A -> B -> A, A -> none -> A)
   *  or changes twice is listed, with the stretch's takes, the take before it first. Films only: a take going Pending on
   *  the same film serves the same value. THE ONE RULE every replay asserts it by: the what-if's and measure's cold start
   *  (services.identity.WhatIfResolve), the drift slices and legs (scripts.IdentityDrift). */
  def unsteady(byAnswers: String => Boolean): Seq[Unsteady] = {
    val moving = steps.indices.filterNot(i => byAnswers(steps(i))).toSet
    def taken(s: Seen) = Taken(steps(s.step), s.served, s.moved)
    last.iterator.flatMap { case (key, only) =>
      val seen   = changes.getOrElse(key, Vector(only))
      val starts = seen.indices.filter(i => i == 0 || (seen(i - 1).step + 1 to seen(i).step).exists(moving))
      starts.zip(starts.drop(1) :+ seen.size).flatMap { case (from, until) =>
        val before = if (from == 0) Taken("start", Served(NoFilm, "nothing served yet"), moved = true) else taken(seen(from - 1))
        val takes  = before +: seen.slice(from, until).map(taken)
        Option.when(Unsteady.films(takes).size > 2)(Unsteady(key, takes))
      }
    }.toSeq.sortBy(_.key)(using ListingKey.ordering)
  }

  /** How many of `keys` served no film at each recorded step where `finalTake` (the settled data's) has one: what R1's
   *  waits cost while the data comes in. Nothing served yet is no film. */
  def servedNone(keys: Iterable[ListingKey], finalTake: ListingKey => String): Vector[Int] = {
    val delta = Array.fill(steps.size + 1)(0)
    keys.iterator.filter(finalTake(_) != NoFilm).foreach { key =>
      val seen      = last.get(key).fold(Vector.empty[Seen])(only => changes.getOrElse(key, Vector(only)))
      val stretches = (0 -> NoFilm) +: seen.map(s => s.step -> s.served.film)
      stretches.zip(stretches.drop(1).map(_._1) :+ steps.size).foreach { case ((from, film), until) =>
        if (film == NoFilm && until > from) { delta(from) += 1; delta(until) -= 1 }
      }
    }
    delta.toVector.scanLeft(0)(_ + _).slice(1, steps.size + 1)
  }
}

object TakeFlips {

  /** No film served: the take of a listing that holds none. */
  val NoFilm = "none"

  /** A listing's served take: its film (`tmdb:<id>`, `<source>:<id>` or `none`) and the path that decided it; `pending`,
   *  whether an answer its decision reads was still pending then: a provisional take, film or none, and no take;
   *  `standing`, whether it is Pending on its cluster's last settled film, kept while the cluster waits for every listing
   *  in it, one that joined included (`agreement.StageWaits.standing`; the owner, 2026-12-05: "keep current take for
   *  everyone including new one until it changes"). */
  final case class Served(film: String, path: String, pending: Boolean = false, standing: Boolean = false) {
    /** R1's wait with no film: Pending, serving none. */
    def waiting: Boolean = pending && film == NoFilm
  }

  private final case class Seen(step: Int, served: Served, moved: Boolean)

  /** One take a listing was served from `step` on; `moved` — whether its deciding inputs changed at that step. */
  final case class Taken(step: String, served: Served, moved: Boolean) {
    def line: String = s"${served.film} [$step${if (moved) "" else ", inputs unchanged"}: ${served.path}]"
  }

  /** A take served against R1 ([[TakeFlips.wrongTakes]]): `take`, after `before`, where the full data takes `finalFilm`. */
  final case class Wrong(key: ListingKey, before: Option[Taken], take: Taken, finalFilm: String) {
    def line: String = s"${key.venue} | ${key.rawTitle}: ${before.fold("first take")(_.line)} -> ${take.line}" +
      s"${if (take.served.pending) " (Pending)" else ""}; the full data takes $finalFilm"
  }

  /** A listing whose served film changed more than once in one stretch of answers coming in ([[TakeFlips.unsteady]]):
   *  the stretch's takes, the one served before it first. */
  final case class Unsteady(key: ListingKey, takes: Vector[Taken]) {
    def films: String = Unsteady.films(takes).mkString(" -> ")
    def line: String  = s"${key.venue} | ${key.rawTitle}: ${takes.map(_.line).mkString(" -> ")}"
    /** Whether a VALUE came in between -- a film, or no film -- the stretch changing more than once but for two things.
     *  A cluster's settled film standing while it waits ([[Served.standing]]) is kept by the owner's decision
     *  (2026-12-05, "keep current take for everyone including new one until it changes"), for a listing that joined too.
     *  And a wait with no film a RESTART began (`restarted`, its step: a deploy), the waits on from it included, is the
     *  one known cause the gates let pass: [[agreement.StandingTakes]] keeps nothing over a restart (A -> none -> A),
     *  identity design, owner `identity`. Every other in-between value fails. */
    def inBetween(restarted: String => Boolean): Boolean = {
      var kept = Vector(takes.head)
      var restartWait = false
      var i = 1   // a loop, not a fold or foreach: a lambda here is compiled into TakeFlips' object and would weigh it as logic
      while (i < takes.size) {
        val t = takes(i)
        restartWait = t.served.waiting && (restartWait || restarted(t.step))
        if (!t.served.standing && !restartWait) kept :+= t
        i += 1
      }
      Unsteady.films(kept).size > 2
    }
    /** [[inBetween]] with every wait with no film let pass: what a ref before 2026-12-05 asks (the what-if lays this file
     *  into every ref it compiles, scripts/identity_what_if_cli_context.py's TOOL_FILES). */
    def inBetween: Boolean = inBetween(_ => true)
  }

  /** `films` with each film that repeats the one before it dropped. */
  def withoutRepeats(films: Seq[String]): Vector[String] =
    films.foldLeft(Vector.empty[String])((seen, film) => if (seen.lastOption.contains(film)) seen else seen :+ film)

  object Unsteady {
    /** The films served one after another, a repeat of the one before dropped. */
    def films(takes: Vector[Taken]): Vector[String] =
      withoutRepeats(takes.map(_.served.film))
  }

  /** A listing whose take flip-flopped: every take it was served, the first included. */
  final case class Flip(key: ListingKey, takes: Vector[Taken]) {
    def reasons: Seq[String] = Flip.reasons(takes)
    def films: String        = takes.map(_.served.film).mkString(" -> ")
    def line: String         = s"${key.venue} | ${key.rawTitle}: ${takes.map(_.line).mkString(" -> ")} (${reasons.mkString("; ")})"
  }

  object Flip {
    def reasons(takes: Vector[Taken]): Seq[String] = {
      // a take an answer was pending for -- a film or none -- is provisional, no take; a none with nothing pending is a take
      // given up, kept in the sequence
      val sequence  = withoutRepeats(takes.map(_.served).filterNot(_.pending).map(_.film))
      val back      = sequence.indices.exists(i => sequence(i) != NoFilm && sequence.indexOf(sequence(i)) < i)
      val films     = withoutRepeats(sequence.filter(_ != NoFilm))
      // a step served Pending is skipped (a provisional take is no take): neither a take left nor a change with inputs
      // unchanged; nor is a step that only decided the film it served provisionally, nor one ending a wait with no film
      // (R1: a cluster waits undecided, [[agreement.StandingTakes]])
      val unchanged = takes.indices.drop(1).filter { i =>
        val (t, before) = (takes(i), takes(i - 1).served)
        !t.moved && !t.served.pending && t.served.film != before.film && !(before.pending && before.film == NoFilm)
      }.map(takes(_).step)
      Seq(
        Option.when(back)("back to a film it left"),
        Option.when(!back && films.size > 2)(s"moved between films ${films.size - 1} times"),
        Option.when(unchanged.nonEmpty)(s"changed with its inputs unchanged at ${unchanged.mkString(", ")}")).flatten
    }
  }
}
