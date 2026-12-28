package services.review

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.time.Instant

import models.ListingKey

/** What a reviewer said about a cluster. `Undo` withdraws the answer the cluster's card showed ([[ReviewAnswers.current]]). */
enum ReviewVerdict(val code: String, val label: String) derives CanEqual {
  /** The film the card shows (the resolver's match, or its best candidate no veto denied) is the cluster's film. */
  case Right       extends ReviewVerdict("right", "Right")
  /** The film the card shows is NOT the cluster's film. */
  case Wrong       extends ReviewVerdict("wrong", "Wrong")
  /** The cluster's film is the one `ref` names ("This film" on a candidate, or "Other film"). */
  case Film        extends ReviewVerdict("film", "Other film")
  /** None of the candidates shown is the cluster's film. */
  case NoneOfThese extends ReviewVerdict("none", "None of these")
  /** The cluster bills an event, not a film. */
  case Event       extends ReviewVerdict("event", "Not a film")
  /** The cluster bills two films or more at once. */
  case Bill        extends ReviewVerdict("bill", "Double bill")
  /** The reviewer cannot tell the cluster's film: off the list, and nothing to label. */
  case Unsure      extends ReviewVerdict("unsure", "Can't determine")
  case Undo        extends ReviewVerdict("undo", "Undo")
}

object ReviewVerdict {
  def byCode(code: String): Option[ReviewVerdict] = values.find(_.code == code)
}

/** Which review page an answer was given on. */
enum ReviewPage(val code: String, val title: String) derives CanEqual {
  case Queue     extends ReviewPage("queue", "Queue (unmatched)")
  case Matchable extends ReviewPage("matchable", "Matchable but unmatched")
  case Recent    extends ReviewPage("recent", "Recently matched")
  /** The takes agents judged or flagged for the user ([[ReviewDigest]]): one listing and film each. Its code stays `digest`:
   *  the stored answers carry it. */
  case Digest    extends ReviewPage("digest", "Agent-judged")
}

object ReviewPage {
  /** The published review pages before these named the queue `review`. */
  def byCode(code: String): Option[ReviewPage] =
    if code == "review" then Some(Queue) else values.find(_.code == code)
}

/** One listing of a cluster, as an answer remembers it: enough to tell it again after the cluster's
 *  membership moves, and to write its `identity-judgements.tsv` row. `year`/`directors` are what the VENUE stated. */
final case class ReviewMember(venue: String, rawTitle: String, page: Option[String],
                              year: Option[Int] = None, directors: Seq[String] = Nil) {
  /** The listing this member is: its venue and page, or its venue and raw title when it has no page. */
  def identity: String = venue + "\u0000" + page.getOrElse(rawTitle)
}

object ReviewMember {
  def of(key: ListingKey): ReviewMember = key match {
    case ListingKey.Native(venue, page, raw)          => ReviewMember(venue, raw, Some(page))
    case ListingKey.Published(venue, raw, year, dirs) => ReviewMember(venue, raw, None, year, dirs)
  }
}

/** A film as an answer remembers it: its ref and the facts a contradiction is checked against. */
final case class FilmFacts(ref: FilmRef, title: Option[String] = None, year: Option[Int] = None, directors: Seq[String] = Nil) {
  def describe: String = title.fold(ref.render)(t => t + year.fold("")(y => s" ($y)"))
}

/**
 * One answer, as stored. Answers are never rewritten: a changed mind is a newer answer for the same
 * cluster, and `Undo` withdraws the one the card showed ([[ReviewAnswers.current]]) — so the whole history stays readable.
 *
 * @param clusterId [[ReviewClusterId]] of the members as the card showed them
 * @param shown     the film the card put forward (the match, the best candidate no veto denied, or the labelled film)
 * @param warnings  where the venue's own facts contradict the film the answer chose
 * @param legacyId  the item id of an answer imported from the hand-built review pages
 */
final case class ReviewAnswer(clusterId: ReviewClusterId, country: String, page: ReviewPage, verdict: ReviewVerdict,
                              ref: Option[FilmRef], shown: Option[FilmFacts], title: String, members: Seq[ReviewMember],
                              who: String, at: Instant, warnings: Seq[String] = Nil, legacyId: Option[LegacyAnswerId] = None) {
  /** The film this answer says the cluster IS, if it names one. */
  def chosen: Option[FilmRef] = verdict match {
    case ReviewVerdict.Right => shown.map(_.ref)
    case ReviewVerdict.Film  => ref
    case _                   => None
  }
}

object ReviewAnswer {
  /** One answer as the answers' history lists it ([[ReviewAnswers.history]], `GET /debug/review/answers`). */
  def historyJson(a: ReviewAnswer): play.api.libs.json.JsObject = play.api.libs.json.Json.obj(
    "clusterId" -> a.clusterId, "country" -> a.country, "page" -> a.page.code, "verdict" -> a.verdict.code,
    "ref" -> a.ref.map(_.render), "shown" -> a.shown.map(_.ref.render), "title" -> a.title, "who" -> a.who,
    "at" -> a.at.toString, "warnings" -> a.warnings, "legacyId" -> a.legacyId)
}

/** A cluster's stable id (CLAUDE.md, "Typed ids, not strings"): a digest of its members' identities, whatever order the model
 *  lists them in, or the one listing and film the Agent-judged tab answers. */
opaque type ReviewClusterId = String

object ReviewClusterId {
  def apply(value: String): ReviewClusterId = value
  extension (id: ReviewClusterId) def value: String = id
  given CanEqual[ReviewClusterId, ReviewClusterId] = CanEqual.derived
  given play.api.libs.json.Writes[ReviewClusterId] = play.api.libs.json.Writes.of[String]

  def of(members: Seq[ReviewMember]): ReviewClusterId = {
    val digest = MessageDigest.getInstance("SHA-256")
      .digest(members.map(_.identity).distinct.sorted.mkString("\u0001").getBytes(StandardCharsets.UTF_8))
    digest.take(8).map(b => f"${b & 0xff}%02x").mkString
  }
}
