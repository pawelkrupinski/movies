package services.enrichment

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Try

import clients.tools.AnyMethodByUrlHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.es.OcineWire
import services.cinemas.pl.{KinoGrunwaldWire, KinoKreskaWire, MsiWire}
import tools.{HttpRead, ReadOutcome, WireReads}

/** THE PROOF of the HttpRead.json conversion (temporary: deleted once it has run). Every recorded body of every caller,
 *  and one-value mutations of each (a field removed, made a number, a string, null; nested too), read the OLD way --
 *  `HttpRead.jsonObject` and the caller's frozen parse over the raw object -- and the NEW way -- `HttpRead.json` into the
 *  caller's wire class and its parse now. An answer must be the same value, an absence the same absence, and a failed
 *  read a failed read on both sides. */
class HttpReadWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val Url = "https://upstream.example/x"

  private def fixtures(directory: String): Seq[String] =
    Files.list(Paths.get(s"test/resources/fixtures/$directory")).iterator.asScala.toSeq
      .filter(_.toString.endsWith(".json")).sortBy(_.toString).map((p: Path) => Files.readString(p))

  /** The body and its one-value mutations, every object field to depth 4 (an array's first element walked). */
  private def mutations(body: String): Seq[String] = {
    def walk(js: JsValue, depth: Int): Seq[JsValue] = js match {
      case o: JsObject if depth < 4 =>
        o.fields.toSeq.flatMap { case (k, v) =>
          Seq(o - k, o + (k -> JsNumber(7)), o + (k -> JsString("x")), o + (k -> JsNull), o + (k -> Json.arr())) ++
            walk(v, depth + 1).map(m => o + (k -> m))
        }
      case JsArray(items) if items.nonEmpty && depth < 4 => walk(items.head, depth + 1).map(m => JsArray(m +: items.tail))
      case _ => Nil
    }
    val all = Try(Json.parse(body)).toOption.toSeq.flatMap(js => walk(js, 0)).map(Json.stringify)
    val step = math.max(1, all.size / 400)  // sampled evenly past 400 variants
    body +: all.zipWithIndex.collect { case (m, i) if i % step == 0 => m }
  }

  /** An outcome as compared: an answer's value, an absence's reason, or "failed" (a failure's message is free to differ). */
  private def compared[A](read: => ReadOutcome[A]): String = Try(read).fold(_ => "threw", {
    case ReadOutcome.Answered(v)  => s"answered $v"
    case ReadOutcome.Absent(r)    => s"absent $r"
    case ReadOutcome.Failed(_)    => "failed"
  })

  private var bodies, mismatches = 0

  private def prove[W: Reads, A](directory: String*)(old: JsObject => ReadOutcome[A])(now: W => ReadOutcome[A]): Unit =
    directory.flatMap(fixtures).flatMap(mutations).foreach { body =>
      val fetch = new AnyMethodByUrlHttpFetch(_ => body)
      val before = compared(HttpRead.jsonObject(fetch, Url)(old))
      val after  = compared(HttpRead.json(fetch, Url)(now))
      bodies += 1
      if (before != after) { mismatches += 1; info(s"MISMATCH $directory: $before vs $after on ${body.take(200)}") }
    }

  // ---- the frozen parsers, as they read the raw object before the conversion ----

  private def frozenTitleAnswer(js: JsObject): ReadOutcome[JsObject] = js.as[ImdbWire.Answer] match {
    case ImdbWire.Answer(Some(ImdbWire.Data(Some(_)))) => ReadOutcome.Answered(js)
    case ImdbWire.Answer(Some(_))                      => ReadOutcome.none("IMDb has no such title")
    case ImdbWire.Answer(None)                         => ReadOutcome.unexpectedBody(Url, "no GraphQL data", js.toString)
  }
  private def frozenSuggestions(js: JsObject): ReadOutcome[JsObject] =
    if (js.as[ImdbWire.Suggestions].d.isDefined) ReadOutcome.Answered(js) else ReadOutcome.unexpectedBody(Url, "no 'd'", js.toString)
  private def frozenDataOf(js: JsObject): ReadOutcome[JsObject] = js.as(using WireReads.lenient[JsObject]("data")) match {
    case Some(data) => ReadOutcome.Answered(data)
    case None       => ReadOutcome.unexpectedBody(Url, "no GraphQL data", js.toString)
  }
  private def frozenMetas(js: JsObject): ReadOutcome[Seq[CinemetaWire.Meta]] = js.as[CinemetaWire.Catalogue].metas match {
    case Some(metas) if metas.isEmpty => ReadOutcome.none("Cinemeta: no metas")
    case Some(metas)                  => ReadOutcome.Answered(metas)
    case None                         => ReadOutcome.unexpectedBody(Url, "no 'metas' array", js.toString)
  }
  private val NoneErrors = Set("Movie not found!", "Incorrect IMDb ID.", "Too many results.")
  private def frozenOmdb(js: JsObject): ReadOutcome[JsObject] = js.as[OmdbWire.Envelope] match {
    case OmdbWire.Envelope(Some("True"), _)                              => ReadOutcome.Answered(js)
    case OmdbWire.Envelope(_, Some(error)) if NoneErrors.contains(error) => ReadOutcome.none(s"OMDb: $error")
    case OmdbWire.Envelope(_, error)                                     => ReadOutcome.unexpectedBody(Url, s"OMDb error $error", js.toString)
  }
  private def frozenWikidata[A](parse: JsValue => Option[A])(js: JsObject): ReadOutcome[A] =
    parse(js).fold(ReadOutcome.unexpectedBody(Url, "none", js.toString))(ReadOutcome.Answered(_))
  private def wikidata[W, A](parse: W => Option[A])(w: W): ReadOutcome[A] =
    parse(w).fold(ReadOutcome.unexpectedBody(Url, "none", w.toString))(ReadOutcome.Answered(_))

  "HttpRead.json" should "read every caller's recorded bodies and their mutations as jsonObject and the frozen parse did" in {
    OMDbClient.answer(Url, OmdbWire.Answer(OmdbWire.Envelope(None, Some("Movie not found!")), ())) shouldBe ReadOutcome.none("OMDb: Movie not found!")
    // IMDb: GraphQL answers (lookup, details, titles, identity record) and suggestions (findId, suggestedIds, suggestionsFor).
    prove[ImdbWire.Answer, String]("imdb")(js => frozenTitleAnswer(js).map(j => ImdbClient.detailsIn(ImdbWire.titleOf(j.as[ImdbWire.Answer])).toString +
        ImdbClient.titlesIn(j) + ImdbClient.identityRecordIn(j)))(
      (a: ImdbWire.Answer) => ImdbClient.titleAnswer(a).map(b => ImdbClient.detailsIn(ImdbWire.titleOf(b)).toString + ImdbClient.titlesIn(b) + ImdbClient.identityRecordIn(b)))
    prove[ImdbWire.Suggestions, String]("imdb")(js => frozenSuggestions(js).map(j => ImdbClient.suggestedIn(j).toString))(
      (s: ImdbWire.Suggestions) => ImdbClient.suggestionsAnswer(Url, s).map(x => ImdbClient.suggestedOf(x).toString))
    // IMDb's own search.
    prove[ImdbSearchWire.Envelope, String]("imdb")(js => frozenDataOf(js).map { d =>
      val data = d.as[ImdbSearchWire.Data]; s"${ImdbSearch.searchedTitlesIn(data)} ${ImdbSearch.peopleIn(data)} ${ImdbSearch.directingCreditsIn(data)}"
    })((e: ImdbSearchWire.Envelope) => ImdbSearch.dataOf(e).map(data =>
      s"${ImdbSearch.searchedTitlesIn(data)} ${ImdbSearch.peopleIn(data)} ${ImdbSearch.directingCreditsIn(data)}"))
    // Cinemeta's catalogue.
    prove[CinemetaWire.Catalogue, Seq[CinemetaWire.Meta]]("cinemeta")(frozenMetas)(CinemetaClient.metasOf(Url, _))
    // OMDb: a title or id record, and a search.
    prove[OmdbWire.Answer[OmdbWire.Record], String]("omdb")(js => frozenOmdb(js).map(j => OMDbClient.candidateFrom(j: JsValue).toString))(
      (a: OmdbWire.Answer[OmdbWire.Record]) => OMDbClient.answer(Url, a).map(r => OMDbClient.candidateFrom(r).toString))
    prove[OmdbWire.Answer[OmdbWire.Search], String]("omdb")(js => frozenOmdb(js).map(j => OMDbClient.searchedImdbIds(j.as[OmdbWire.Search]).toString))(
      (a: OmdbWire.Answer[OmdbWire.Search]) => OMDbClient.answer(Url, a).map(s => OMDbClient.searchedImdbIds(s).toString))
    // Filmweb: info, preview, rating, search -- each decoded straight into its wire class before and after.
    prove[FilmwebWire.Info, String]("filmweb")(js => ReadOutcome.Answered(js.as[FilmwebWire.Info].toString))((w: FilmwebWire.Info) => ReadOutcome.Answered(w.toString))
    prove[FilmwebWire.Preview, String]("filmweb")(js => ReadOutcome.Answered(js.as[FilmwebWire.Preview].toString))((w: FilmwebWire.Preview) => ReadOutcome.Answered(w.toString))
    prove[FilmwebWire.Rating, String]("filmweb")(js => ReadOutcome.Answered(js.as[FilmwebWire.Rating].toString))((w: FilmwebWire.Rating) => ReadOutcome.Answered(w.toString))
    prove[FilmwebWire.Search, String]("filmweb")(js => ReadOutcome.Answered(js.as[FilmwebWire.Search].toString))((w: FilmwebWire.Search) => ReadOutcome.Answered(w.toString))
    // Wikidata: search hits, entities, sparql, finds.
    prove[WikidataWire.Search, Seq[String]]("wikidata")(frozenWikidata(WikidataClient.searchHitIds(_: JsValue)))(wikidata((s: WikidataWire.Search) => WikidataClient.searchHitIds(s)))
    prove[WikidataWire.Entities, String]("wikidata")(frozenWikidata(js => js.as[WikidataWire.Entities].entities.map(_.toString)))(
      wikidata((e: WikidataWire.Entities) => e.entities.map(_.toString)))
    prove[WikidataWire.Sparql, String]("wikidata")(frozenWikidata(js => js.as[WikidataWire.Sparql].results.flatMap(_.bindings).map(_.toString)))(
      wikidata((s: WikidataWire.Sparql) => s.results.flatMap(_.bindings).map(_.toString)))
    prove[WikidataWire.Finds, String]("wikidata")(frozenWikidata(js => WikidataClient.searchedItems(js.as[WikidataWire.Finds]).map(_.toString)))(
      wikidata((f: WikidataWire.Finds) => WikidataClient.searchedItems(f).map(_.toString)))
    // The scrapers: Kino Grunwald's feed, Kino Kreska's envelope, MSI's event labels, Ocine's film.
    prove[KinoGrunwaldWire.Feed, String]("kino-grunwald")(js => ReadOutcome.Answered(js.as[KinoGrunwaldWire.Feed].toString))((w: KinoGrunwaldWire.Feed) => ReadOutcome.Answered(w.toString))
    prove[KinoKreskaWire.Envelope, String]("kino-kreska", "kino-kreska-empty")(js => ReadOutcome.Answered(js.as[KinoKreskaWire.Envelope].toString))(
      (w: KinoKreskaWire.Envelope) => ReadOutcome.Answered(w.toString))
    prove[MsiWire.Feed, String]("msi-kino-slonce", "msi-production", "kino-charlie-msi")(js => ReadOutcome.Answered(js.as[MsiWire.Feed].toString))(
      (w: MsiWire.Feed) => ReadOutcome.Answered(w.toString))
    prove[OcineWire.Film, String]("ocine")(js => ReadOutcome.Answered(js.as[OcineWire.Film].toString))((w: OcineWire.Film) => ReadOutcome.Answered(w.toString))
    info(s"$bodies bodies read both ways, $mismatches mismatches")
    mismatches shouldBe 0
  }
}
