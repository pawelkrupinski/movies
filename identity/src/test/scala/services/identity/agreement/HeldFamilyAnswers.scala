package services.identity.agreement

import models.TmdbId
import services.identity.measures.IdentityMeasures
import services.identity.vocabulary.{Answer, PosterAnswers, PosterHash, PosterQuestion, VoterFamily}

/** A family answering from what it holds: every title search (by any of a record's titles) and record known, no person
 *  search, and the venues' `programmes` (a venue it holds none of not answered yet) — or, `unanswered`, nothing known yet. */
final class HeldFamilyAnswers(val family: VoterFamily, records: Map[String, SourceRecord], unanswered: Boolean = false, stale: Boolean = false,
                              programmes: Map[String, Seq[Showing]] = Map.empty)
    extends FamilyAnswers {
  override def fresh(question: String): Boolean = !stale && !unanswered
  def titled(text: String): Answer[Seq[SourceHit]] =
    if (unanswered) Answer.Unknown
    else Answer.Known(records.toSeq.sortBy(_._1).collect { case (id, record) if record.film.titles.map(IdentityMeasures.key).contains(IdentityMeasures.key(text)) =>
      SourceHit(id, record.film.title, record.film.originalTitle, record.film.year) })
  def directedBy(name: String): Answer[Seq[SourceHit]] = if (unanswered) Answer.Unknown else Answer.Known(Nil)
  def record(id: String): Answer[Option[SourceRecord]] = if (unanswered) Answer.Unknown else Answer.Known(records.get(id))
  override def showing(venue: String): Answer[Seq[Showing]] =
    if (unanswered) Answer.Unknown else programmes.get(venue).fold[Answer[Seq[Showing]]](Answer.Unknown)(Answer.Known(_))
}

object HeldFamilyAnswers {
  /** Every family holding nothing: each search finds no film and each record is none. */
  def silent: Map[VoterFamily, FamilyAnswers] = silentIn(VoterFamily.values.toSeq*)

  /** Just `families`, each holding nothing. */
  def silentIn(families: VoterFamily*): Map[VoterFamily, HeldFamilyAnswers] =
    families.map(family => family -> new HeldFamilyAnswers(family, Map.empty)).toMap
}

/** The posters' hashes held: a venue poster or a film not held is not hashed yet; one `unreadable` was given up on (filed
 *  as no poster after its fetch kept failing); one `stale` is read, and due to be asked again. */
final class HeldPosters(venues: Map[String, Option[PosterHash]], films: Map[Int, Seq[PosterHash]],
                        unreadable: Set[PosterQuestion] = Set.empty,
                        stale: Set[PosterQuestion] = Set.empty) extends PosterAnswers {
  def venue(url: String): Answer[Option[PosterHash]] = HeldPosters.held(venues, url)
  def film(tmdbId: TmdbId): Answer[Seq[PosterHash]]     = HeldPosters.held(films, tmdbId.value)
  override def unread(question: PosterQuestion): Boolean = unreadable(question)
  override def fresh(question: PosterQuestion): Boolean  = !stale(question)
}

object HeldPosters {
  /** What `answers` holds for `key`, not answered yet when it holds nothing. */
  def held[K, A](answers: Map[K, A], key: K): Answer[A] = answers.get(key).fold[Answer[A]](Answer.Unknown)(Answer.Known(_))
}

/** Every venue poster hashed as `shown`, and the films' posters hashed as they are `filed`: a film not filed yet is not
 *  hashed yet. */
final class FilingPosters(shown: PosterHash, initial: Map[Int, Seq[PosterHash]]) extends PosterAnswers {
  private var films = initial
  def filed(tmdbId: Int, hashes: Seq[PosterHash]): Unit = films = films + (tmdbId -> hashes)
  def venue(url: String): Answer[Option[PosterHash]] = Answer.Known(Some(shown))
  def film(tmdbId: TmdbId): Answer[Seq[PosterHash]]     = HeldPosters.held(films, tmdbId.value)
}

/** A family holding `records`, none of its questions answered until `answering`. */
final class LateFamilyAnswers(val family: VoterFamily, records: Map[String, SourceRecord], answering: => Boolean) extends FamilyAnswers {
  private def held = new HeldFamilyAnswers(family, records, unanswered = !answering)
  def titled(text: String): Answer[Seq[SourceHit]]     = held.titled(text)
  def directedBy(name: String): Answer[Seq[SourceHit]] = held.directedBy(name)
  def record(id: String): Answer[Option[SourceRecord]] = held.record(id)
  override def fresh(question: String): Boolean        = held.fresh(question)
}
