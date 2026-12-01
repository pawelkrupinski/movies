package tools.mixedfixture

import java.nio.file.{Files, Path}
import java.time.{Clock, Instant}

// MixedEffectsSpec's fixture: the shapes the Scala `mixed` measure tells apart (CLAUDE.md, "Side effects live at the
// leaves"), read from their class files. Each effect site's line is asserted by the marker comment on it.

/** A port, and its adapter: a leaf that implements it and reads the clock itself -- its calls are no sites. */
trait Stamps { def now(): Instant }
final class ClockStamps(clock: Clock) extends Stamps {
  def now(): Instant = { val at = clock.instant(); if (at.getEpochSecond > 0 && at.getNano >= 0) at else Instant.EPOCH }
}

/** The mixed shape: it reads through the port and decides in one method. */
final class MixedRefresher(stamps: Stamps) {
  def refresh(counts: Seq[Int]): Int = {
    val at = stamps.now() // site: port
    if (counts.isEmpty) 0 else if (at.getEpochSecond > 10) counts.sum else counts.size
  }
  /** Its effect inside a lambda: the lambda's call is a site on its own line. */
  def stamped(counts: Seq[Int]): Seq[Instant] = counts.map(_ => stamps.now()) // site: lambda
}

/** The split shape: a pure decision over values already read, and a thin orchestrator. */
object Refresh {
  def decide(counts: Seq[Int], at: Instant): Int = if (counts.isEmpty) 0 else if (at.getEpochSecond > 10) counts.sum else counts.size
}
final class SplitRefresher(stamps: Stamps) {
  def refresh(counts: Seq[Int]): Int = Refresh.decide(counts, stamps.now()) // site: orchestrator
}

/** A direct touch of the world, with no port: no adapter, so its call is a site. */
object Present {
  def nested(path: Path): Boolean = { val there = Files.exists(path); there && path.getNameCount > 1 } // site: direct
}

/** Logging only: an effect, never one that makes a method mixed. */
final class Noted(log: org.slf4j.Logger) {
  def note(counts: Seq[Int]): Int = { if (counts.isEmpty) log.info("none") else log.info("some"); counts.size }
}

/** A by-name argument: the clock read in `Dating.build`'s thunk runs where `Dated` evaluates it, so that is its site. */
final class Dated(today: => Instant) {
  def stamp(): Instant = today // site: evaluated
}
object Dating {
  def build(clock: Clock): Dated = new Dated(clock.instant())
}

/** An eager call is charged to its caller. */
object Eager {
  def at(clock: Clock): Instant = clock.instant() // site: eager
}

/** A by-name argument of a method runs at once, like a library combinator's: its caller's site, not the combinator's. */
object Guarding {
  def guarded[T](body: => T): T = body
  def guardedAt(clock: Clock): Instant = guarded(clock.instant()) // site: method argument
}
