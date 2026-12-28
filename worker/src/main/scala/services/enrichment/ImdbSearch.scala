package services.enrichment

import models.{ImdbId, ImdbPersonId}
import play.api.libs.json.*
import tools.{HttpFetch, HttpRead, ReadOutcome}

/**
 * IMDb's own search, GraphQL `mainSearch` on [[ImdbClient.Endpoint]]: titles in any language IMDb lists them under, and
 * the people a name finds with the films they directed — what the identity resolver's IMDb family asks
 * (`services.agreementasks.ImdbFamily`), beside [[ImdbClient]]'s suggestions and records.
 */
final class ImdbSearch(http: HttpFetch) {
  import ImdbSearch.*

  /** IMDb's own title search for `text`, best first: GraphQL `mainSearch`, which matches a title in ANY language IMDb
   *  lists it under (its AKAs: "Księga pustyni" finds "L'enfant du désert"), unlike the suggestion endpoint's
   *  prefix match on the English display title. Films and film-like titles only ([[IdentityTitleTypes]]). Empty for
   *  a blank text or when IMDb finds nothing; a failed read throws. */
  def searchTitles(text: String): Seq[SearchedTitle] =
    if text.trim.isEmpty then Nil else mainSearch(titleSearchBody(text)).fold(Seq.empty[SearchedTitle])(searchedTitlesIn)

  /** The films the people IMDb's own name search finds for `name` directed — the first [[DirectorsAsked]] people,
   *  each with their directing credits in IMDb's order: the director path IMDb offers beside its title search.
   *  Empty when IMDb finds nobody by that name; a failed read throws. */
  def directedBy(name: String): Seq[ImdbId] =
    if name.trim.isEmpty then Nil
    else mainSearch(nameSearchBody(name)).fold(Seq.empty[ImdbPersonId])(peopleIn).take(DirectorsAsked)
      .flatMap(person => graphQlData(directingCreditsBody(person)).fold(Seq.empty[ImdbId])(directingCreditsIn)).distinct

  /** A GraphQL answer's `data` object, whatever it holds; a body that is not GraphQL's `{"data":…}` throws. */
  private def graphQlData(query: String): Option[ImdbSearchWire.Data] =
    HttpRead.postJson(http, ImdbClient.Endpoint, query)(dataOf).toOptionOrThrow

  private def mainSearch(query: String): Option[ImdbSearchWire.Data] = graphQlData(query).filter(_.mainSearch.isDefined)
}

object ImdbSearch {
  /** A GraphQL answer's `data` object: an answer without one is an unexpected body. */
  def dataOf(envelope: ImdbSearchWire.Envelope): ReadOutcome[ImdbSearchWire.Data] = envelope.data match {
    case Some(data) => ReadOutcome.Answered(data)
    case None       => ReadOutcome.unexpectedBody(ImdbClient.Endpoint, "no GraphQL data", envelope.toString)
  }

  /** One title IMDb's own search found: its id, display title, year and IMDb's type for it ("movie", "short", …). */
  final case class SearchedTitle(id: ImdbId, title: String, year: Option[Int], titleType: String)

  /** The title types a cinema listing can be: a film of any length, made for cinema, TV or video — never a series. */
  val IdentityTitleTypes: Set[String] = Set("movie", "tvMovie", "short", "video", "tvSpecial", "tvShort")
  /** How many of the people IMDb's name search finds for a credited name have their directing credits read. */
  val DirectorsAsked: Int = 2
  /** How many results a [[titleSearchBody]] asks for. */
  val TitleSearchResults: Int = 8

  private val TitleSearchQuery = "query TitleSearch($text:String!,$first:Int!){mainSearch(first:$first, options:{searchTerm:$text, " +
    "type:TITLE, includeAdult:false}){edges{node{entity{... on Title{id titleText{text} releaseYear{year} titleType{id}}}}}}}"
  def titleSearchBody(text: String): String =
    Json.stringify(Json.obj("query" -> TitleSearchQuery, "variables" -> Json.obj("text" -> text, "first" -> TitleSearchResults)))
  /** The film-like titles a [[titleSearchBody]] answer's `data` lists, in IMDb's order. */
  def searchedTitlesIn(data: ImdbSearchWire.Data): Seq[SearchedTitle] =
    entitiesIn(data).flatMap { entity =>
      for
        id    <- entity.id.filter(_.startsWith("tt"))
        kind  <- entity.titleType.flatMap(_.id) if IdentityTitleTypes(kind)
        title <- entity.titleText.flatMap(_.text).filter(_.trim.nonEmpty)
      yield SearchedTitle(ImdbId(id), title, entity.releaseYear.flatMap(_.year), kind)
    }.distinctBy(_.id)

  /** The entities a `mainSearch` answer's `data` lists, in IMDb's order. */
  private def entitiesIn(data: ImdbSearchWire.Data): Seq[ImdbSearchWire.Entity] =
    data.mainSearch.flatMap(_.edges).getOrElse(Nil).flatMap(_.node.flatMap(_.entity))

  private val NameSearchQuery = "query NameSearch($text:String!){mainSearch(first:3, options:{searchTerm:$text, type:NAME}){edges{node{entity{... on Name{id}}}}}}"
  def nameSearchBody(name: String): String = Json.stringify(Json.obj("query" -> NameSearchQuery, "variables" -> Json.obj("text" -> name)))
  /** The people a [[nameSearchBody]] answer's `data` lists, in IMDb's order. */
  def peopleIn(data: ImdbSearchWire.Data): Seq[ImdbPersonId] =
    entitiesIn(data).flatMap(_.id).filter(_.startsWith("nm")).map(ImdbPersonId(_))

  private val DirectingCreditsQuery = "query DirectingCredits($id:ID!){name(id:$id){credits(first:100, filter:{categories:[\"director\"]})" +
    "{edges{node{title{id titleType{id}}}}}}}"
  def directingCreditsBody(personId: ImdbPersonId): String = ImdbClient.askingId(DirectingCreditsQuery, personId.value)
  /** The film-like titles a [[directingCreditsBody]] answer's `data` credits the person with directing. */
  def directingCreditsIn(data: ImdbSearchWire.Data): Seq[ImdbId] =
    data.name.flatMap(_.credits).flatMap(_.edges).getOrElse(Nil).flatMap(_.node.flatMap(_.title)).flatMap { title =>
      title.id.filter(_ => title.titleType.flatMap(_.id).exists(IdentityTitleTypes)).map(ImdbId(_))
    }.distinct
}
