package services.identity.agreement

import models.TmdbId
import services.identity.measures.{FactRelations, Film}

/** Whether two films' credited directors share one: the same person (`Shared`), other people (`Apart`), or a record credits none. */
enum DirectorOverlap derives CanEqual {
  case Shared, Apart, Unknown
}

/**
 * What the agreement stage makes of the evidence against a film the MODEL took ([[AgreementStage]]'s corrections): each
 * independent kind of evidence that names another film than the model's, or contradicts it —
 *
 *  - [[Filmweb]]: the venues' own Filmweb programmes list another film under the listing's title on its days
 *    ([[VenueListings]]), one whose year or director the model's record contradicts ([[contradicts]]);
 *  - [[Poster]]: a venue poster matches another candidate and not the model's film ([[services.identity.PosterEvidence.veto]]);
 *  - [[Families]]: more of the other film database families take another film than take the model's.
 *
 * The take is WITHDRAWN (the cluster left without a film) when Filmweb's programme contradicts it, or when the posters
 * and the families name the same other film and the two films share no director — a TMDB duplicate or a re-release's
 * record shares its film's director (UK "Queen Rock Montreal", 2024 and 2007, both Saul Swimmer's). It is SWITCHED to
 * the other film only where two kinds of evidence or more name that same TMDB film, the two sharing no director.
 * Measured over the five recorded corpora (2026-10-06, `model-take-audit.tsv`): the poster veto alone contradicted 10
 * takes, 4 of them wrong; Filmweb's programmes 2 prod clusters, both wrong; every take the rules below correct was wrong.
 * Wrong beats missing: a withdrawal costs a card its film, a wrong take
 * shows the wrong one.
 */
object Correction {
  val Filmweb  = "filmweb"
  val Poster   = "poster"
  val Families = "families"

  /** One kind of evidence against the model's take: the TMDB film it names instead (none: a film TMDB holds no record
   *  of, or one it only contradicts), and what it says, for the explanation. */
  final case class Against(evidence: String, film: Option[TmdbId], says: String)

  /** The correction: the film switched to (`None`: withdrawn), and the line that explains it. */
  final case class Outcome(film: Option[TmdbId], line: String)

  /** The correction as one rule id: `correction:` (switched to another film) or `withdrawal:` (left with none), then the
   *  evidence it rests on, read off its line — the kinds it names (`families+poster`), `relay` for a relay superseded by a
   *  newer record, `broadcast` for a stage work's broadcast record. What a take-change line and the rule-firing count
   *  name a correction by ([[services.identity.DecidedBy]]). */
  def ruleOf(outcome: Outcome): String = {
    val says     = outcome.line match {
      case SaysAfterTheTake(said) => said.nn // `.nn`: the said group is mandatory
      case line                   => line.split(" — ", 2).lift(1).fold("")(_.nn) // `.nn`: split's pieces are never null
    }
    val named    = Seq(Families, Filmweb, Poster).filter(kind => says.contains(s"$kind: "))
    val evidence = if says.startsWith("relay: ") then Seq("relay") else if named.nonEmpty then named else Seq("broadcast")
    s"${if outcome.film.isDefined then "correction" else "withdrawal"}:${evidence.mkString("+")}"
  }

  /** What a correction's line says after the take it names ([[Film.titled]], or `tmdb <id>` for a record unread) and the
   *  kinds it switched by: the first ` — ` after the take's closing quote and year, never one inside its title
   *  ("'Opera — Tosca' (2018)"). */
  private val SaysAfterTheTake = """(?s)^(?:withdrawn|corrected from) (?:'.*?'(?: \(\d{4}\))?|tmdb \d+)(?: by [a-z]+(?: and [a-z]+)*)? — (.*)$""".r

  /** The take corrected, if the evidence says so. `sharesDirector(film)`: do `film` and the model's share a director —
   *  [[DirectorOverlap.Unknown]] where either record credits none, which never lets a correction stand on the guard. */
  def decide(model: String, against: Seq[Against], sharesDirector: TmdbId => DirectorOverlap): Option[Outcome] = {
    def says = against.map(a => s"${a.evidence}: ${a.says}").mkString("; ")
    val apart = (film: TmdbId) => sharesDirector(film) == DirectorOverlap.Apart
    // a film two kinds of evidence or more name, sharing no director with the model's: the take switches to it
    val named = against.flatMap(a => a.film.map(_ -> a.evidence)).distinct.groupMap(_._1)(_._2).filter { case (film, kinds) => kinds.size >= 2 && apart(film) }
    named.toSeq match {
      case Seq((film, kinds)) => Some(Outcome(Some(film), s"corrected from $model by ${kinds.sorted.mkString(" and ")} — $says"))
      case _ =>
        val filmweb = against.exists(_.evidence == Filmweb)
        val postersAndFamilies = against.filter(_.evidence == Poster).flatMap(_.film).exists(film =>
          against.exists(a => a.evidence == Families && a.film.contains(film)) && apart(film))
        Option.when(filmweb || postersAndFamilies)(Outcome(None, s"withdrawn $model — $says"))
    }
  }

  /** Does `record` (another database's film) contradict `model` (the model's TMDB film) by its facts — years more than
   *  one apart, or directors who are other people, sharing no name's stem ([[FactRelations.otherPeople]])? A missing fact contradicts
   *  nothing: a title alone never does. */
  def contradicts(record: Film, model: Film): Boolean =
    FactRelations.yearsApart(record.year, model.year) ||
      FactRelations.otherPeople(record.directors.getOrElse(Nil), model.directors.getOrElse(Nil))

  /** Do two films' credited directors share one — the same person, or a shared name's stem ("Simona Risi", "Simona
   *  Lina Risi")? `None` where either credits none. */
  def shareDirector(a: Seq[String], b: Seq[String]): DirectorOverlap =
    if a.nonEmpty && b.nonEmpty then { if FactRelations.otherPeople(a, b) then DirectorOverlap.Apart else DirectorOverlap.Shared }
    else DirectorOverlap.Unknown

}
