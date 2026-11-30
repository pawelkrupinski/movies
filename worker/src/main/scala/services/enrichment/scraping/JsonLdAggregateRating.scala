package services.enrichment.scraping

import play.api.libs.json.JsValue
import tools.{JsonLdNodes, JsonScalars}

/**
 * Helper for parsing the `aggregateRating.ratingValue` field out of a page's
 * `<script type="application/ld+json">` block — the schema.org structured-
 * data signal that both Metacritic and Rotten Tomatoes use to publish their
 * critic-aggregate scores. CLAUDE.md threshold-2 extraction; MC and RT had
 * the same select-parse-pluck idiom, only the post-filter differed.
 *
 * The block can appear several times on a page (canonical metadata,
 * breadcrumb, etc.); we iterate and return the first `ratingValue` that
 * parses as an Int. Callers apply their own range filter (RT clamps to
 * 0–100, MC does not) on top of the result.
 */
object JsonLdAggregateRating {

  private val YearRegex = "(19\\d{2}|20\\d{2})".r

  /** A page's JSON-LD nodes, parsed once: a probe checks a page's year, its director and its
   *  score, and parsing the whole page with Jsoup for each was three parses of one page. */
  final case class JsonLd(nodes: JsonLdNodes) {

    /** First numeric `aggregateRating.ratingValue` found in any JSON-LD node, parsed as Int. The
     *  JSON-LD spec allows both numeric and string values, so we accept either. None when the page
     *  has no JSON-LD, no `aggregateRating`, or only non-numeric values. */
    def rating: Option[Int] = nodes.all.iterator.flatMap(JsonLdNodes.aggregateRating).nextOption()

    /** The film's `director` names, if it names any.
     *
     *  Metacritic publishes them as `"director":[{"@type":"Person","name":"…"}]`.
     *  A rating site's page is identified by its TITLE and YEAR alone otherwise,
     *  and that is not always enough: Metacritic carries TWO 2025 films called
     *  "Dreams" — Michel Franco's and Dag Johan Haugerud's — so title+year matched
     *  both and the first won, giving Franco's film the Norwegian one's score. The
     *  director is what tells them apart, exactly as it does in the TMDB walk. */
    def directorNames: Set[String] = movieNames("director").toSet

    /** The `actor` names, in the page's order: the cast a page publishes beside its director. */
    def actorNames: Seq[String] = movieNames("actor").distinct

    /** The film's own name — the `Movie` node's `name`. */
    def name: Option[String] = movie.flatMap(js => JsonScalars.text(js \ "name"))

    /** The `Movie` node's `duration` as written (an ISO 8601 duration, or a site's own reading of one). */
    def duration: Option[String] = movie.flatMap(js => JsonScalars.text(js \ "duration"))

    /** Whether the page describes a film at all: a site answering 200 for a page it holds no film under (Metacritic's
     *  soft 404, 2026-11-25: a page titled "Metacritic" with no `Movie` node) is no film's page. */
    def describesFilm: Boolean = movie.isDefined

    /** The four-digit year from the film's `datePublished` (schema.org publishes it as an ISO date
     *  like "1994-07-22"). Used to validate that a probed movie page is actually the film we're
     *  resolving — a title-slug can collide with an unrelated film of the same name (e.g. "The
     *  North" 2026 de-articles to the slug of Rob Reiner's "North" 1994). None when the `Movie`
     *  node carries no parseable `datePublished`. */
    def datePublishedYear: Option[Int] =
      movie.flatMap(js => (js \ "datePublished").asOpt[String]).flatMap(YearRegex.findFirstIn).map(_.toInt)

    /** The node describing the film itself (`"@type":"Movie"`): a page also carries trailers' `VideoObject`s, whose
     *  `name`, `duration`, date and credits are the trailer's. */
    private def movie: Option[JsValue] = nodes.ofType("Movie").headOption

    /** A `Movie` credit field's names: one entry or an array, each a `Person` node or a bare name. */
    private def movieNames(field: String): Seq[String] =
      movie.toSeq.flatMap { js =>
        val node = js \ field
        node.asOpt[Seq[JsValue]].getOrElse(node.asOpt[JsValue].toSeq).flatMap(p => (p \ "name").asOpt[String].orElse(p.asOpt[String]))
      }.map(_.trim).filter(_.nonEmpty)
  }

  /** The page's JSON-LD nodes, read without building its DOM ([[JsonLdNodes]]). */
  def of(html: String): JsonLd = JsonLd(JsonLdNodes.of(html))

  def parseInt(html: String): Option[Int]      = of(html).rating
  def directorNames(html: String): Set[String] = of(html).directorNames
}
