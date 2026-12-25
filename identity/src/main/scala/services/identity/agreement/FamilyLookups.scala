package services.identity.agreement

import models.TmdbId
import scala.collection.mutable

import services.identity.measures.Film
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit}
import services.titles.TitleContainment

/** A family's answers as the resolver's lookups — the family as the film database, as TMDB is to the model. Its ids
 *  are numbered as this resolve meets them (it asks its questions in one sorted order), so the resolve is a function of
 *  the answers; the venues' own detail pages beside them. Every answer is one `answers` HOLDS ([[FamilyResolveKeys.Held]]):
 *  the resolve is decided over them in rounds ([[FamilyResolveKeys.resolved]]), each of its candidate rounds -- the pages'
 *  presence, the pages, the searches, the records -- held whole before it is asked ([[HeldRoundLookups]]), so a round
 *  not held yet is read in one. */
final class FamilyLookups(answers: FamilyResolveKeys.Held, listingTitles: Seq[String] = Nil)
    extends HeldRoundLookups[FamilyResolveKeys.ResolveKey[?]](answers.hold) {
  import FamilyKeys.{Directed, Record, Titled}
  import FamilyResolveKeys.{HasPage, Page}

  private val numbers = mutable.LinkedHashMap.empty[String, TmdbId]
  private val named   = mutable.HashMap.empty[TmdbId, SourceHit]
  /** Each numbered film's best place in a search that named it: what [[worthReading]] reads. */
  private val bestRank = mutable.HashMap.empty[TmdbId, Int]
  private val listingTokens: Set[String] = listingTitles.flatMap(TitleContainment.tokens).toSet
  private val read    = mutable.LinkedHashMap.empty[String, SourceRecord]
  /** Every film's record this resolve read, in the order it read them. */
  def weighed: Seq[SourceRecord] = read.values.toSeq
  private def hitOf(hit: SourceHit): Hit = {
    val number = numbers.getOrElseUpdate(hit.id, TmdbId(numbers.size + 1))
    named.getOrElseUpdate(number, hit): Unit
    Hit(number, hit.title, hit.originalTitle, hit.year, 0.0)
  }
  /** The family's own id of a film this resolve numbered. */
  def idOf(number: TmdbId): Option[String] = named.get(number).map(_.id)
  override def numbersFilmsByTmdbId: Boolean = false

  override def hasDetail(listing: Listing): Boolean                  = answers.hasPage(listing)
  override def detail(listing: Listing): Answer[Option[DetailFacts]] = answers.page(listing)

  protected def presenceOf(listing: Listing): FamilyResolveKeys.ResolveKey[?] = HasPage(listing)
  /** A round's keys ([[FamilyResolveKeys.Held.hold]]): only the searches and records the family is asked. */
  protected def roundOf(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Iterable[FamilyResolveKeys.ResolveKey[?]] =
    details.map(Page(_)) ++ queries.flatMap(searchOf) ++ films.flatMap(recordOf)

  override def candidates(query: CandidateQuery): Answer[Seq[Hit]] =
    searchOf(query).fold[Answer[Seq[Hit]]](Answer.Known(Nil))(answers(_).map(ranked))
  /** The family's search a query asks: none of a non-Latin title on a Latin-only family, nor of a director on one
   *  whose director searches never decided a take, nor of any other query. */
  private def searchOf(query: CandidateQuery): Option[FamilyKeys.AnswerKey[Seq[SourceHit]]] = query match {
    case CandidateQuery.Title(text) if answers.family.latinTitlesOnly && !tools.LatinScript.hasLetter(text) => None
    case CandidateQuery.Title(text)    => Some(Titled(answers.family, text))
    case CandidateQuery.Director(_) if !answers.family.searchesDirectors => None
    case CandidateQuery.Director(name) => Some(Directed(answers.family, name))
    case _                             => None
  }
  private def ranked(hits: Seq[SourceHit]): Seq[Hit] = hits.zipWithIndex.map { case (hit, rank) =>
    val numbered = hitOf(hit)
    bestRank.updateWith(numbered.tmdbId)(was => Some(was.fold(rank)(_ min rank))): Unit
    numbered
  }

  /** Is a numbered film's record worth asking for? Its search ranked it first, or its title shares a word with the
   *  listing's, or the search gave no title to judge it by — and in any case within the first [[FamilyLookups.Records]]
   *  a search returned. A hit failing that is read as no record (`film` is `None`): its question is never asked.
   *  Replayed on prod's answers (2026-10-05): ~29% fewer questions, 45% fewer record fetches, no agreed film lost —
   *  the first hit kept whatever its title (it rescues translated titles), the cap at 6 (4 lost one). */
  private def worthReading(number: TmdbId, hit: SourceHit): Boolean = bestRank.get(number).forall { rank =>
    rank < FamilyLookups.Records && (rank == 0 || {
      val titles = (Seq(hit.title) ++ hit.originalTitle).filter(_.nonEmpty)
      titles.isEmpty || titles.exists(title => TitleContainment.tokens(title).exists(listingTokens))
    })
  }

  override def film(number: TmdbId): Answer[Option[Film]] =
    recordOf(number).fold[Answer[Option[Film]]](Answer.Known(None)) { key =>
      val answer = answers(key)
      answer.answered.flatten.foreach(record => read(key.id) = record)
      answer.map(_.map(_.film))
    }
  /** The record a numbered film's read asks: none of one this resolve did not number, or not [[worthReading]]. */
  private def recordOf(number: TmdbId): Option[Record] =
    named.get(number).filter(worthReading(number, _)).map(hit => Record(answers.family, hit.id))
}

object FamilyLookups {
  /** How many of a search's films are read at most. */
  val Records = 6
}
