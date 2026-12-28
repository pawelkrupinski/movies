package services.agreementasks

import models.{ImdbId, TmdbId}
import services.tmdb.{FamilyAnswerStore, QuestionPolicies, TmdbStore}
import java.time.Clock

import org.bson.{BsonDocument, BsonInt32, BsonString}
import org.mongodb.scala.bson.BsonArray
import services.enrichment.{LetterboxdClient, WikidataClient}
import services.identity.*
import services.identity.vocabulary.toAnswer
import services.identity.vocabulary.{Answer, BsonFields, CatalogueAnswers, CatalogueHit, CatalogueId, CatalogueLinkPages, CatalogueLinks, CatalogueQuestion, CatalogueSources}

/**
 * The catalogue mappings the agreement's catalogue take reads ([[agreement.Catalogue]]): what each catalogue id maps to,
 * and the catalogue ids a venue's film page links — filed once asked and read from here; one not filed yet is a gap
 * ([[Answer.Unknown]]) the queue asks, never "no film". Filed among the families' answers (`answers`:
 * `identity_family_answers`, kept long and counted in its `version`, recorded in the unmatched-cluster fixtures with
 * them), under `catalogue|<source>|<id>` and `catalogue-page|<url>`. A page is read only where a venue client declares
 * its pages link a catalogue (`pages`); any other page links none.
 */
final class CatalogueAnswerStore(answers: FamilyAnswerStore, clock: Clock, pages: Seq[CatalogueLinkPages]) extends CatalogueAnswers {
  import CatalogueAnswerStore.*

  def linked(page: String): Answer[Seq[CatalogueId]] =
    if CatalogueLinks.pagesOf(page, pages).isEmpty then Answer.Known(Nil)
    else answers.document(pageId(page)).map(linksOf).toAnswer

  def mapped(id: CatalogueId): Answer[Seq[CatalogueHit]] =
    answers.document(idOf(id)).map(hitsOf).toAnswer

  def fileMapped(id: CatalogueId, hits: Seq[CatalogueHit]): Unit = answers.put(idOf(id), new BsonDocument("hits", BsonArray.fromIterable(hits.map { hit =>
    val d = new BsonDocument("via", BsonString(hit.via))
    hit.item.foreach(item => d.append("item", BsonString(item)))
    hit.tmdb.foreach(tmdb => d.append("tmdb", BsonInt32(tmdb.value)))
    hit.imdb.foreach(imdb => d.append("imdb", BsonString(imdb.value)))
    d
  })))

  def filePage(page: String, links: Seq[CatalogueId]): Unit = answers.put(pageId(page), new BsonDocument("links", BsonArray.fromIterable(links.map(id =>
    new BsonDocument("source", BsonString(id.source)).append("id", BsonString(id.id))))))

  /** Is the question's answer missing, or older than its kind keeps it ([[QuestionPolicies]]): a mapping found for
   *  `CatalogueMappedAge`, one Wikidata states on no item yet for `CatalogueUnmappedAge` (it gains items), a page's links
   *  for `CataloguePageAge`? */
  def wanted(question: CatalogueQuestion): Boolean = {
    val held = answers.document(answerId(question))   // read once: its age is judged on this document
    held.forall(TmdbStore.olderThan(_, ageOf(question, held), clock))
  }
}

object CatalogueAnswerStore {
  def idOf(id: CatalogueId): String = s"catalogue|${id.source}|${id.id}"
  def pageId(page: String): String  = s"catalogue-page|$page"

  /** The id a question's answer is filed under. */
  private def answerId(question: CatalogueQuestion): String = question match {
    case CatalogueQuestion.Page(url) => pageId(url)
    case CatalogueQuestion.Id(of)    => idOf(of)
  }

  /** How long the question's `held` answer is kept: a page's links, a mapping found, or one Wikidata states on no item yet. */
  private[agreementasks] def ageOf(question: CatalogueQuestion, held: Option[BsonDocument]): scala.concurrent.duration.FiniteDuration = question match {
    case CatalogueQuestion.Page(_) => QuestionPolicies.CataloguePageAge
    case CatalogueQuestion.Id(_)   => if held.exists(d => hitsOf(d).nonEmpty) then QuestionPolicies.CatalogueMappedAge else QuestionPolicies.CatalogueUnmappedAge
  }

  private def hitsOf(d: BsonDocument): Seq[CatalogueHit] =
    BsonFields.documentsOf(d, "hits").map { h =>
      CatalogueHit(Option(h.get("item")).map(_.asString.getValue), Option(h.get("tmdb")).map(id => TmdbId(id.asInt32.getValue)),
        Option(h.get("imdb")).map(id => ImdbId(id.asString.getValue)), h.getString("via").getValue)
    }
  private def linksOf(d: BsonDocument): Seq[CatalogueId] =
    BsonFields.documentsOf(d, "links")
      .map(l => CatalogueId(l.getString("source").getValue, l.getString("id").getValue))
}

/** Maps catalogue ids to the films they name — batched: one call for many ids of one source. An id absent from the
 *  result maps to nothing; a failed read throws, to be asked again. */
trait CatalogueMapping {
  def map(ids: Seq[CatalogueId]): Map[CatalogueId, Seq[CatalogueHit]]
}

/** Each catalogue Wikidata states ([[CatalogueSources.ByWikidata]]) mapped by one SPARQL query a batch, the items' TMDB
 *  and IMDb ids with them; a Letterboxd slug no item states, by its own film page's TMDB and IMDb ids. */
final class WikidataCatalogueMapping(wikidata: WikidataClient, letterboxd: LetterboxdClient) extends CatalogueMapping {
  import WikidataCatalogueMapping.{letterboxdHits, statedHits}

  def map(ids: Seq[CatalogueId]): Map[CatalogueId, Seq[CatalogueHit]] =
    ids.distinct.groupBy(_.source).toSeq.sortBy(_._1).flatMap { case (source, of) =>
      CatalogueSources.ByWikidata.get(source).toSeq.flatMap(mapped => mapOf(mapped, of))
    }.toMap

  /** One catalogue's ids, by one query: what Wikidata states of each, else — a Letterboxd slug — its own film page's ids. */
  private def mapOf(mapped: CatalogueSources.Mapped, of: Seq[CatalogueId]): Seq[(CatalogueId, Seq[CatalogueHit])] = {
    val stated = wikidata.itemsStating(mapped.properties, of.map(id => mapped.spelled(id.id)))
    of.flatMap(id => statedHits(stated.getOrElse(mapped.spelled(id.id), Nil)).orElse(onItsPage(mapped, id)).map(id -> _))
  }

  private def onItsPage(mapped: CatalogueSources.Mapped, id: CatalogueId): Option[Seq[CatalogueHit]] =
    if mapped.source == CatalogueSources.Letterboxd.source then letterboxd.bySlug(id.id).flatMap(letterboxdHits) else None
}

object WikidataCatalogueMapping {
  /** The hits of the items Wikidata states for an id: none when it states none. */
  def statedHits(items: Seq[WikidataClient.StatingItem]): Option[Seq[CatalogueHit]] =
    Option.when(items.nonEmpty)(items.map(i => CatalogueHit(Some(i.item), i.tmdbId, i.imdbId, s"Wikidata ${i.property}")))

  /** The hit of a Letterboxd film page's ids: none when the page carries neither. */
  def letterboxdHits(found: LetterboxdClient.FilmIds): Option[Seq[CatalogueHit]] =
    Option.when(found.tmdbId.isDefined || found.imdbId.isDefined)(Seq(CatalogueHit(None, found.tmdbId, found.imdbId, "Letterboxd")))
}
