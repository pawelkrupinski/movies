package services.identity

import java.util.Locale

import models.{FilmId, ListingKey, TmdbId}
import services.identity.measures.{DecisionTrace, Listing, ResolverDecision}

/** A listing still published whose take a projection changed — THE change list every reader of what a projection changed
 *  reads (the take-change lines and counter, the staging screen, the drift check's kinds): one per listing, with its film
 *  and its decision's basis before and after, read off what the projection's writes did to the stored film the listing
 *  is on ([[LiveProjectionIndex.written]]).
 *
 *  A listing on a stored film (`previousFilm`, which held TMDB film `before`) whose cluster now takes another TMDB film
 *  (`after`) MOVED: `lost`, `gained` or `changed`. A listing on no stored film yet that a cluster now holds was DECIDED
 *  (`previousFilm` and `before` none, `after` the film it took or none) — `joined` ([[TakeChange.Placing]]) when its cluster holds a listing on a
 *  stored film already (a re-scraped venue's "NAZA" joining the NAZA match), else a new cluster's. A listing that left
 *  the schedule has no cluster,
 *  and a re-key or merge that keeps the TMDB film changes no take: neither is one. `basisBefore` is the decision the
 *  projection replaced, when it saw it ([[LiveProjectionIndex.priorTake]]), and `prior` that decision whole (its confidence,
 *  last reason, the rule that decided it, its runner-up) for the staging screen to say what the take was before and why;
 *  `basisAfter` the decision that holds it now; `published` the listing as the projection read it, and `formerly` as
 *  it was before its venue last re-published it with other facts ([[LiveProjectionIndex.formerly]]), for the staging
 *  screen to show every fact the decisions weighed and which of them moved; `trigger` what set the projection off; `cause`,
 *  for a move, whether its evidence moved or the code did ([[TakeCauses]]). */
final case class TakeChange(listing: ListingKey, previousFilm: Option[FilmId], before: Option[TmdbId], after: Option[TmdbId],
                            basisBefore: Option[ResolverDecision.Basis] = None, basisAfter: Option[ResolverDecision.Basis] = None,
                            placing: TakeChange.Placing = TakeChange.Placing.NewCluster, prior: Option[TakeChange.Prior] = None,
                            published: Option[Listing] = None, formerly: Option[Listing] = None, trigger: Option[String] = None,
                            cause: Option[TakeChange.Cause] = None) {
  def joined: Boolean = placing == TakeChange.Placing.JoinedPlaced

  def kind: TakeChange.Kind = (previousFilm, before, after) match {
    case (None, _, _) if joined => TakeChange.Kind.Joined
    case (None, _, _)           => TakeChange.Kind.Decided
    case (_, Some(_), None)     => TakeChange.Kind.Lost
    case (_, None, Some(_))     => TakeChange.Kind.Gained
    case _                      => TakeChange.Kind.Changed
  }

  /** A MATCH change — the live alarm's unit, what the take-change lines log and the reversal counts read — rather than a
   *  new listing's first take. */
  def moved: Boolean = previousFilm.isDefined
}

object TakeChange {
  /** Where a newly decided listing's cluster stood: a cluster of its own, or one that already holds a listing on a stored film. */
  enum Placing derives CanEqual { case NewCluster, JoinedPlaced }

  enum Kind {
    case Decided, Joined, Lost, Changed, Gained
    def label: String = toString.toLowerCase(Locale.ROOT)
  }
  object Kind {
    /** The kinds a match change is: every one but a new listing's ([[Decided]], [[Joined]]). */
    val Moves: Seq[Kind] = Seq(Lost, Changed, Gained)
  }

  /** Why a take moved ([[TakeCauses.of]]): what the alert on a build's net losses tells apart, so that only the code's page.
   *  - [[Evidence]]: what the take stood on moved — a listing it rested on left or was re-published otherwise, an answer
   *    was filed, a stored film's TMDB record changed. No stickiness: a take goes when its evidence goes, and that is right;
   *  - [[Code]]: nothing it stood on moved, and the decision did — on a build's first projections, or a decision of this
   *    build replaced on the same inputs;
   *  - [[Regrouped]]: nothing it stood on moved and no decision took another film: the store moved the listing between
   *    films (a slot re-read, a film re-keyed). */
  enum Cause {
    case Evidence, Code, Regrouped
    def label: String = toString.toLowerCase(Locale.ROOT)
  }

  /** A listing still published that a projection's writes moved off stored film `film` (TMDB film `before`) onto NONE:
   *  no take change — the change list holds a listing's moves between films — yet the site shows it on no film from then
   *  on, and nothing said so: a loss VictoriaLogs could not find (UK Cineworld's "The Rings of Power Season 3 Ep 7",
   *  2026-11-21, read so before its history showed otherwise).
   *  Its line names both sides, the listing and the film it left ([[TakeChangeLines.unplaced]]). */
  final case class Unplaced(listing: ListingKey, film: FilmId, before: Option[TmdbId])

  /** The decision a listing's take came from before it moved: its basis, confidence and last reason, the rule that decided
   *  it ([[DecidedBy.of]]), the runner-up its node weighed beside it (its TMDB id) and that node whole — its measures,
   *  score and refusals against the film it held. */
  final case class Prior(basis: ResolverDecision.Basis, confidence: Double, reason: Option[String], decidedBy: Option[String] = None,
                         runnerUp: Option[TmdbId] = None, node: Option[DecisionTrace.Node] = None)

  object Prior {
    /** The take `decision` gave listing `key`, as the take before a later decision's. */
    def of(decision: ResolverDecision, key: ListingKey): Prior = {
      val node = decision.trace.nodes.get(key)
      Prior(decision.basis, decision.confidence, decision.explanation.lastOption, Some(DecidedBy.of(decision, key)),
        node.flatMap(_.runnerUp).map(_.film), node)
    }
  }
}
