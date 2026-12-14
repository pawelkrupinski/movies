package services.enrichment

import models.ImdbId
import java.net.URLEncoder
import java.nio.charset.StandardCharsets

import play.api.libs.json.*
import services.titles.SamePerson
import services.titles.TitleMatch
import tools.{HttpFetch, HttpRead, ReadOutcome}

/**
 * Direct IMDb ratings via the public CDN GraphQL endpoint that imdb.com itself
 * uses. Returns the same rating you'd see on the IMDb title page.
 *
 * Endpoint:
 *   POST https://caching.graphql.imdb.com/
 *   body: GraphQL { title(id) { ratingsSummary { aggregateRating voteCount } } }
 *
 * Note: IMDb's API disclaimer says "Public, commercial, and/or non-private use
 * of the IMDb data provided by this API is not allowed". This is the same
 * licensing they apply to all their unofficial APIs.
 */
class ImdbClient(http: HttpFetch) {
  import ImdbClient._

  /** Live IMDb rating. `None` means IMDb ANSWERED and the film has no usable
   *  rating (no such title, or a title carrying none). A read that failed — the
   *  CDN block, a throttle, a server error, a timeout — throws, because the
   *  caller must be able to tell "no rating" from "we never found out": see
   *  [[tools.ReadOutcome]] and the 2026-07-30 IMDb outage it documents. */
  def lookup(imdbId: ImdbId): Option[Double] =
    graphQl(askingId(RatingQuery, imdbId.value)).flatMap(ratingOf)

  /** POST one GraphQL query and return its response. `None` when IMDb answered that it
   *  has no such title (a 404, or `data.title` null); a response that is not GraphQL's
   *  `{"data":…}` object — a CDN error page relayed as a 200, a bare `{"errors":…}` —
   *  throws: it used to be parsed in `Try(...).toOption`, which read a page that is not
   *  IMDb's answer as "no rating". */
  private def graphQl(query: String): Option[ImdbWire.Answer] =
    HttpRead.postJson(http, Endpoint, query)(titleAnswer).toOptionOrThrow

  def parseRating(body: String): Option[Double] = ratingOf(Json.parse(body).as[ImdbWire.Answer])

  private def ratingOf(answer: ImdbWire.Answer): Option[Double] = ImdbClient.ratingIn(ImdbWire.titleOf(answer))

  /** One GraphQL POST that returns rating + director + top cast + the
   *  English-language title and poster. Used by the IMDb enrichment stage
   *  to fill the `SourceData(Imdb)` slot in a single round-trip even when
   *  TMDB already supplied the IMDb id.
   *
   *  `principalCredits` carries up to ~10 directors/writers/stars in the
   *  same shape the title page uses. We pick the Directors block and the
   *  Stars block; cast names join into one comma-separated string capped
   *  at `MaxCastNames` to match TMDB's shape.
   *
   *  IMDb's `plot.plotText.plainText` is the English long-form synopsis
   *  — deliberately NOT fetched. Polish-audience film cards should show
   *  Polish copy (cinema-scraped or TMDB's pl-PL `overview`); IMDb's
   *  English plot used to win the merged-synopsis "longest wins" rule on
   *  rows where the cinema-side synopsis was short or missing, producing
   *  inappropriate English blurbs for Polish films. */
  def details(imdbId: ImdbId): Option[ImdbClient.Details] =
    graphQl(askingId(DetailsQuery, imdbId.value)).map(detailsOf)

  def parseDetails(body: String): ImdbClient.Details = detailsOf(Json.parse(body).as[ImdbWire.Answer])

  private def detailsOf(answer: ImdbWire.Answer): ImdbClient.Details = ImdbClient.detailsIn(ImdbWire.titleOf(answer))

  /** Find an IMDb tt-id by title (+ optional year) using IMDb's public
   *  suggestion endpoint — the same JSON the imdb.com header autocomplete
   *  hits. Used as a fallback when TMDB resolves a film but has no IMDb
   *  cross-reference yet (e.g. "Mortal Kombat II" 2026).
   *
   *  Endpoint: GET `https://v3.sg.media-imdb.com/suggestion/{prefix}/{q}.json`.
   *  No auth. The `prefix` segment is conventionally the lowercase first
   *  letter of the query; for non-ASCII titles we fall back to `x` which the
   *  endpoint also accepts.
   *
   *  Conservative match: only `qid == "movie"` entries qualify. An exact
   *  case-insensitive deburr-normalised title match wins (year-closest breaks
   *  ties, rank — lower = more popular — is the final tie-breaker). Failing
   *  that, a foreign film whose IMDb display title is its international/English
   *  name (e.g. Polish "Kumotry" → IMDb "Double Trouble") is accepted only
   *  when it is IMDb's top movie suggestion AND its year matches the one we
   *  already know from TMDB. Otherwise None — a wrong id pollutes ratings +
   *  RT lookups downstream.
   *
   *  The `directors` overload adds a last-resort: when neither the title-match
   *  nor the year-corroborated foreign-title path fires, all movie candidates
   *  are checked for a director overlap via `disambiguateByDirector`. */
  def findId(title: String, year: Option[Int]): Option[ImdbId] = findId(title, year, Set.empty)

  def findId(title: String, year: Option[Int], directors: Set[String]): Option[ImdbId] =
    if (title.trim.isEmpty) None
    else suggestions(title).flatMap(answer => bestSuggestion(answer, title, year).orElse(disambiguateByDirector(answer, directors)))

  /** The IMDb ids of the first [[ImdbClient.SuggestedMovies]] films IMDb's suggestion endpoint suggests for
   *  `title`, in IMDb's order — whatever title it DISPLAYS them under: it matches a query against a film's
   *  other-language titles too, and shows its original ("Superfutrzak i złośliwa wiewiórka" suggests only
   *  tt35166699, displayed as the Finnish "Supermarsu ja suuri huijaus"). No choice between them: the identity
   *  resolver's candidate path (`TmdbIdentityLookups`), which weighs each on the listing's facts. Empty for a
   *  blank title or a query IMDb does not know; a failed read throws, as `http` threw it, and so does a body
   *  that is not JSON — it is no answer, and an empty list here is stored as one. */
  def suggestedIds(title: String): Seq[ImdbId] =
    if (title.trim.isEmpty) Nil
    else suggestions(title).toSeq.flatMap(answer => ImdbClient.suggested(moviesIn(answer)))

  /** IMDb's movie suggestions for `title`, as read: empty for a blank title; a failed read throws. */
  private[services] def suggestedMovies(title: String): Seq[Suggestion] = suggestionsFor(title).movies

  /** IMDb's suggestions for `title` as read — its movies, and the directors among the people it suggests — from one
   *  request: empty for a blank title; a failed read throws. */
  private[services] def suggestionsFor(title: String): Suggested =
    if (title.trim.isEmpty) Suggested(Nil, Nil) else suggestions(title).fold(Suggested(Nil, Nil))(suggestedOf)

  /** Every title IMDb lists `imdbId` under: its title, its original and its AKAs, in IMDb's order. Empty for a
   *  title IMDb does not have; a failed read throws. */
  def titlesOf(imdbId: ImdbId): Seq[String] = graphQl(titlesQueryBody(imdbId)).fold(Seq.empty[String])(answer => titlesIn(answer))

  /** IMDb's record of `imdbId` as the identity measures read it ([[identityRecordIn]]); `None` when IMDb has no such
   *  title; a failed read throws. */
  def identityRecord(imdbId: ImdbId): Option[services.identity.measures.Film] =
    graphQl(ImdbClient.identityRecordBody(imdbId)).flatMap(answer => ImdbClient.identityRecordIn(answer))

  /** The suggestion endpoint's answer for `title`: an object carrying its `d` array
   *  (empty when IMDb knows nothing by that name). Anything else is a failed read. */
  private def suggestions(title: String): Option[ImdbWire.Suggestions] = {
    val url = suggestionUrl(title)
    HttpRead.json(http, url)(suggestionsAnswer(url, _)).toOptionOrThrow
  }

  /** Director-based fallback: when `parseSuggestions` finds no title match (the
   *  film may be listed under a different or international title on IMDb), consider
   *  ALL suggestion-API movie candidates and pick the one whose director list
   *  overlaps with `directors`. This covers AKA/foreign-title cases where the year
   *  also isn't yet set on IMDb, so neither the exact-title nor the year-corroborated
   *  foreign-title paths in `parseSuggestions` can fire.
   *
   *  Returns None when 0 or multiple candidates match — never guesses.
   *  Requires director data on the IMDb side; skips candidates with empty director
   *  lists so an undocumented entry doesn't accidentally match. */
  private def disambiguateByDirector(answer: ImdbWire.Suggestions, directors: Set[String]): Option[ImdbId] =
    if (directors.isEmpty) None
    else ImdbClient.soleDirectorMatch(suggested(moviesIn(answer)).map(id => id -> details(id)), directors)

  /** Parse the IMDb suggestion JSON. See `findId` for the matching rules.
   *  Public for testability — the parsing has enough corner cases (non-tt
   *  ids, video games sharing the title, missing optional fields) that we
   *  want fixture-driven assertions independent of HTTP. */
  def parseSuggestions(body: String, title: String, year: Option[Int]): Option[ImdbId] =
    bestSuggestion(Json.parse(body).as[ImdbWire.Suggestions], title, year)

  private def bestSuggestion(answer: ImdbWire.Suggestions, title: String, year: Option[Int]): Option[ImdbId] = {
    val movies       = ImdbClient.moviesIn(answer)
    val titleMatches = ImdbClient.titleMatches(movies, title)
    val ranked = titleMatches.sortBy { s =>
      val yearDistance = year.flatMap(request => s.year.map(yi => math.abs(yi - request))).getOrElse(Int.MaxValue)
      (yearDistance, s.rank)
    }
    // With a YEAR the ranking above is evidence and the closest year wins. WITHOUT one,
    // several title matches are indistinguishable — refuse rather than let `rank` (IMDb's
    // own popularity ordering) decide, the same discipline `TmdbClient.searchUnique`
    // applies to a multi-hit yearless search on the TMDB side. A wrong id here is not a
    // wrong rating, it is the wrong FILM: it drives the year, director, cast and every
    // rating lookup downstream.
    //
    // One title match is not "unambiguous" either when IMDb itself ranks a DIFFERENT
    // film above it: the endpoint matches the query against AKAs too, and never shows
    // them, so a local title that is another film's AKA looks like one exact hit further
    // down. "Opętanie" answers Żuławski's "Possession" (1981) first — its Polish title —
    // and a 1973 TV film of that exact name at rank ~1M; binding the latter misnamed a
    // 4K revival of the former.
    //
    // The closest year is evidence only when it is CLOSE: a title match IMDb dates more than
    // [[ImdbClient.YearTolerance]] from the row's year is another film of that name ("Tosca"
    // 1941 for a 2027 opera relay, "It" 2017 for Cultplex's "It (1990)"). One IMDb has not
    // dated yet still binds, as before.
    val exact =
      if (year.isDefined) ranked.headOption.filter(s => ImdbClient.yearAgrees(s.year, year)).map(_.id)
      else titleMatches match {
        case Seq(only) if movies.headOption.contains(only) => Some(only.id)
        case _                                             => None
      }
    // Foreign-title fallback: when nothing matches the local title, accept
    // IMDb's #1 suggestion only if it is a movie and its year corroborates the one TMDB
    // gave us. That pair of signals (query relevance + exact year) is enough
    // to bind e.g. "Kumotry"→"Double Trouble" without wild-guessing. IMDb's top TITLE
    // (a `tt` id of any kind; a promo or a person listed ahead of it is no answer — "Twoje
    // imię" leads with a festival link), not its first MOVIE: "It (1990)" answers the 1990
    // miniseries first, and the first movie after it, "Strike It Rich" (1990), merely
    // shares the year.
    val topAnswer = answer.d.getOrElse(Nil).flatMap(_.id).find(_.startsWith("tt"))
    exact.orElse(year.flatMap(request => movies.headOption.collect {
      case s if s.year.contains(request) && topAnswer.contains(s.id) => s.id
    }))
  }
}

object ImdbClient {
  /** How far IMDb's year may sit from the row's and still be the same film: a production
   *  year a year or two before the release a venue or TMDB reports. */
  val YearTolerance: Int = 2

  /** Whether IMDb's `found` year can be the row's `wanted` one — true when either is unknown. */
  private[services] def yearAgrees(found: Option[Int], wanted: Option[Int]): Boolean =
    (for (f <- found; w <- wanted) yield math.abs(f - w) <= YearTolerance).getOrElse(true)

  /** The one candidate whose details name one of `directors`; none when 0 or several do. A candidate with no details,
   *  or with no director on IMDb's side, is no evidence and never matches. */
  private[enrichment] def soleDirectorMatch(read: Seq[(ImdbId, Option[Details])], directors: Set[String]): Option[ImdbId] =
    read.collect { case (id, Some(d)) if d.director.exists(dir => directors.exists(SamePerson(dir, _))) => id } match {
      case Seq(only) => Some(only)
      case _         => None
    }

  val Endpoint                = "https://caching.graphql.imdb.com/"

  /** A GraphQL body asking `query` about the title or person `id`, sent as a JSON object. */
  private[enrichment] def askingId(query: String, id: String): String =
    Json.stringify(Json.obj("query" -> query, "variables" -> Json.obj("id" -> id)))
  /** The id an [[askingId]] body for `query` asks about; `None` for any other body. */
  private def idAsked(query: String, body: String): Option[String] =
    Option.when(body.contains(Json.stringify(JsString(query))))(Json.parse(body).as[ImdbWire.Asked]).flatMap(_.variables.flatMap(_.id))
  /** The names a title's `principalCredits` credit under `category` ("director", "cast"), in IMDb's order. */
  private def creditedNames(credits: Seq[ImdbWire.CreditGroup], category: String): Seq[String] =
    credits.filter(_.category.flatMap(_.id).contains(category)).flatMap(_.credits).flatMap(_.name.flatMap(_.nameText).flatMap(_.text))

  /** A title's rating: IMDb's number when positive and carried by at least [[MinVotes]] votes. */
  private[enrichment] def ratingIn(title: ImdbWire.Title): Option[Double] = {
    val summary = title.ratingsSummary
    // Suppress single-enthusiast ratings the same way TMDB used to —
    // too few votes is noisy and unrepresentative.
    summary.flatMap(_.aggregateRating).filter(_ > 0).filter(_ => summary.flatMap(_.voteCount).getOrElse(0) >= MinVotes)
  }

  /** A title's [[Details]]: IMDb's own fields, each unknown when the answer lacks it. */
  private[enrichment] def detailsIn(title: ImdbWire.Title): Details = {
    val credits = title.principalCredits.getOrElse(Nil)
    Details(
      rating         = ratingIn(title),
      title          = title.titleText.flatMap(_.text).filter(_.nonEmpty),
      originalTitle  = title.originalTitleText.flatMap(_.text).filter(_.nonEmpty),
      director       = creditedNames(credits, "director").filter(_.nonEmpty),
      cast           = creditedNames(credits, "cast").filter(_.nonEmpty).take(MaxCastNames),
      runtimeMinutes = title.runtime.flatMap(_.seconds).map(s => (s / 60).max(1)),
      releaseYear    = title.releaseYear.flatMap(_.year),
      countries      = title.countriesOfOrigin.flatMap(_.countries).getOrElse(Nil).flatMap(_.text).filter(_.nonEmpty),
      posterUrl      = title.primaryImage.flatMap(_.url).filter(_.nonEmpty)
    )
  }

  /** The GraphQL query [[ImdbClient.lookup]] asks: a title's rating and vote count. */
  private val RatingQuery = "query Rating($id:ID!){title(id:$id){ratingsSummary{aggregateRating voteCount}}}"
  /** The GraphQL query [[ImdbClient.details]] asks: rating, credits and title info — the shape IMDb's own title
   *  page header is rendered from. Plot (`plot{plotText{plainText}}`) deliberately omitted; see `details`. */
  private val DetailsQuery =
    """query TitleDetails($id:ID!){
        |  title(id:$id){
        |    titleText{text}
        |    originalTitleText{text}
        |    releaseYear{year}
        |    runtime{seconds}
        |    ratingsSummary{aggregateRating voteCount}
        |    countriesOfOrigin{countries{text}}
        |    primaryImage{url}
        |    principalCredits{
        |      category{id}
        |      credits{name{nameText{text}}}
        |    }
        |  }
        |}""".stripMargin

  /** The GraphQL query [[ImdbClient.titlesOf]] asks: a title's own, original and alternative titles. */
  private val TitlesQuery = "query Titles($id:ID!){title(id:$id){titleText{text} originalTitleText{text} akas(first:100){edges{node{text}}}}}"
  def titlesQueryBody(imdbId: ImdbId): String = askingId(TitlesQuery, imdbId.value)
  /** The IMDb id a [[titlesQueryBody]] asks about; `None` for any other body. */
  def titlesQueryId(body: String): Option[ImdbId] = idAsked(TitlesQuery, body).map(ImdbId(_))
  /** The GraphQL query [[identityRecord]] asks: what the identity measures read of a title — its titles in every
   *  language, year, running time, directors and countries (ISO codes) — in one round-trip. */
  private val IdentityRecordQuery = "query IdentityRecord($id:ID!){title(id:$id){titleText{text} originalTitleText{text} " +
    "releaseYear{year} runtime{seconds} countriesOfOrigin{countries{id}} principalCredits{category{id} credits{name{nameText{text}}}} " +
    "akas(first:100){edges{node{text}}}}}"
  def identityRecordBody(imdbId: ImdbId): String = askingId(IdentityRecordQuery, imdbId.value)
  /** The IMDb id an [[identityRecordBody]] asks about; `None` for any other body. */
  def identityRecordId(body: String): Option[ImdbId] = idAsked(IdentityRecordQuery, body).map(ImdbId(_))
  /** An [[IdentityRecordQuery]] answer as the identity measures read a film; `None` when IMDb has no such title. Its
   *  directors and countries are unknown, not "none", when the answer carries no credits or countries at all. */
  def identityRecordIn(js: JsValue): Option[services.identity.measures.Film] = identityRecordIn(js.as[ImdbWire.Answer])

  /** [[identityRecordIn]] of an answer already decoded. */
  def identityRecordIn(answer: ImdbWire.Answer): Option[services.identity.measures.Film] = {
    val title    = ImdbWire.titleOf(answer)
    val titles   = titlesOf(title)
    val own      = title.titleText.flatMap(_.text).filter(_.trim.nonEmpty).orElse(titles.headOption)
    val directed = title.principalCredits.map(creditedNames(_, "director").filter(_.trim.nonEmpty).distinct)
    val countries = title.countriesOfOrigin.flatMap(_.countries).map(_.flatMap(_.id).filter(_.nonEmpty))
    own.map { name =>
      val original = title.originalTitleText.flatMap(_.text).filter(_.trim.nonEmpty)
      services.identity.measures.Film(
        title             = name,
        originalTitle     = original,
        alternativeTitles = titles.filterNot(t => t == name || original.contains(t)),
        year              = title.releaseYear.flatMap(_.year),
        runtime           = title.runtime.flatMap(_.seconds).map(_ / 60).filter(_ > 0),
        directors         = directed,
        countries         = countries.filter(_.nonEmpty))
    }
  }

  /** The titles a [[TitlesQuery]] answer lists, each once. */
  def titlesIn(js: JsValue): Seq[String] = titlesIn(js.as[ImdbWire.Answer])

  /** [[titlesIn]] of an answer already decoded. */
  def titlesIn(answer: ImdbWire.Answer): Seq[String] = titlesOf(ImdbWire.titleOf(answer))

  private def titlesOf(title: ImdbWire.Title): Seq[String] =
    (title.titleText.flatMap(_.text).toSeq ++ title.originalTitleText.flatMap(_.text) ++
      title.akas.flatMap(_.edges).getOrElse(Nil).flatMap(_.node.flatMap(_.text))).filter(_.trim.nonEmpty).distinct

  /** Which of IMDb's first [[SuggestedMovies]] movie suggestions for `title` IMDb lists under `title` itself, in
   *  any language: the one it displays (`l`), or else one of the titles `titlesOf` reads for it — compared as the
   *  resolver keys titles (`IdentityMeasures.key`: case, accents and punctuation aside, so "Kuźma" is "Kuzma").
   *  `None` while a suggestion's titles are unknown. ONE reading for the live lookups and the store's. */
  def titled(title: String, movies: Seq[Suggestion], titlesOf: ImdbId => Option[Seq[String]]): Option[Seq[ImdbId]] = {
    val wanted = services.identity.measures.IdentityMeasures.key(title)
    val first  = movies.distinctBy(_.id).take(SuggestedMovies)
    val named  = first.map { s =>
      if (wanted.isEmpty) Some(false)
      else if (s.title.exists(services.identity.measures.IdentityMeasures.key(_) == wanted)) Some(true)
      else titlesOf(s.id).map(_.exists(services.identity.measures.IdentityMeasures.key(_) == wanted))
    }
    Option.when(named.forall(_.isDefined))(first.zip(named.flatten).collect { case (s, true) => s.id })
  }
  val SuggestionBase          = "https://v3.sg.media-imdb.com/suggestion"
  /** Leading English article, for treating "The Bodyguard" and "Bodyguard" as the same
   *  claim on a title. English only: IMDb's primary titles are English, and Polish has no
   *  articles to strip. */
  private val LeadingArticle  = """^(?:the|a|an)\s+""".r
  // Mirror the threshold TMDB suppression used: rating with <5 votes is noise.
  val MinVotes: Int    = 5
  // Top-N cap for IMDb's principal cast — matches TMDB's shape.
  val MaxCastNames: Int = 5

  /** The suggestion endpoint's URL for `title`: the query, and a `prefix` segment that is
   *  conventionally its lowercase first letter (`x` for a non-ASCII one, which the endpoint also
   *  accepts). */
  def suggestionUrl(title: String): String = {
    val encoded = URLEncoder.encode(title, StandardCharsets.UTF_8)
    val prefix  = title.trim.headOption.filter(c => c.isLetter && c.toInt < 128).map(_.toLower).getOrElse('x')
    s"$SuggestionBase/$prefix/$encoded.json"
  }

  /** Real film candidates: tt-id, qid "movie". Document order — IMDb returns the best query match
   *  first, popularity padding after. */
  private[services] def movieSuggestions(js: JsValue): Seq[Suggestion] = moviesIn(js.as[ImdbWire.Suggestions])

  private[enrichment] def moviesIn(answer: ImdbWire.Suggestions): Seq[Suggestion] =
    answer.d.getOrElse(Nil)
      .flatMap { entry =>
        for {
          id  <- entry.id if id.startsWith("tt")
          qid <- entry.qid if qid == "movie"
        } yield Suggestion(ImdbId(id), entry.title.map(TitleMatch.deburredFold), entry.year, entry.rank.getOrElse(Int.MaxValue))
      }

  /** The `movies` IMDb titles `title` itself. Deburred on both sides: IMDb stores titles in ASCII
   *  (ł→l, ą→a, ś→s, etc.) while our query titles retain Polish diacritics — and en-dash/em-dash
   *  titles must meet hyphen queries. Both are `TitleMatch.deburredFold`.
   *
   *  A leading article is not a difference. IMDb lists a film under its PRIMARY title, so the
   *  Polish release title "Bodyguard" belongs to "The Bodyguard" (1992) — an AKA this payload never
   *  shows — while an unrelated film carries "Bodyguard" as its own primary title. Bare equality
   *  therefore finds exactly one confident hit and it is the wrong film. Counting the
   *  article-stripped forms as matches too makes the ambiguity VISIBLE rather than letting it
   *  resolve silently. */
  private[services] def titleMatches(movies: Seq[Suggestion], title: String): Seq[Suggestion] = {
    val normalizedTitle = TitleMatch.deburredFold(title)
    def withoutArticle(t: String) = LeadingArticle.replaceFirstIn(t, "")
    movies.filter(_.title.exists { candidate =>
      candidate == normalizedTitle || withoutArticle(candidate) == withoutArticle(normalizedTitle)
    })
  }

  /** One parsed suggestion-endpoint movie row: tt-id plus the fields the
   *  matcher ranks on (lowercased display title, release year, popularity
   *  rank). */
  private[services] final case class Suggestion(id: ImdbId, title: Option[String], year: Option[Int], rank: Int)
  /** What one suggestion request answers: its movies, and the names of the people it suggests known for directing. */
  private[services] final case class Suggested(movies: Seq[Suggestion], directors: Seq[String])
  /** A suggestion answer's movies and directors. */
  private[services] def suggestedIn(js: JsValue): Suggested = suggestedOf(js.as[ImdbWire.Suggestions])
  /** A suggestion answer's movies and directors, from the body as IMDb sent it. */
  private[services] def suggestedInBody(body: String): Suggested = suggestedOf(Json.parse(body).as[ImdbWire.Suggestions])
  private[enrichment] def suggestedOf(answer: ImdbWire.Suggestions): Suggested = Suggested(moviesIn(answer), directorsIn(answer))

  /** A GraphQL answer about one title: it, none when IMDb has no such title, and an unexpected body without `data`. */
  private[enrichment] def titleAnswer(answer: ImdbWire.Answer): ReadOutcome[ImdbWire.Answer] =
    answer match {
      case ImdbWire.Answer(Some(ImdbWire.Data(Some(_)))) => ReadOutcome.Answered(answer)
      case ImdbWire.Answer(Some(_))                      => ReadOutcome.none("IMDb has no such title")
      case ImdbWire.Answer(None)                         => ReadOutcome.unexpectedBody(Endpoint, "no GraphQL data", answer.toString)
    }

  /** A suggestion answer: it when it carries its `d` array (empty when IMDb knows nothing by that name), else an unexpected body. */
  private[enrichment] def suggestionsAnswer(url: String, answer: ImdbWire.Suggestions): ReadOutcome[ImdbWire.Suggestions] =
    if (answer.d.isDefined) ReadOutcome.Answered(answer)
    else ReadOutcome.unexpectedBody(url, "no suggestion array 'd'", answer.toString)

  /** The names of the people IMDb suggests whose description opens with directing ("Director, Next Year, Same Time
   *  (1967)": the profession IMDb knows them for first, then their best-known title), in IMDb's order. A query naming a
   *  director suggests them: DE Caligari's "ES (ULRICH SCHAMONI)" suggests Ulrich Schamoni ahead of any film. */
  private[services] def directorSuggestions(js: JsValue): Seq[String] = directorsIn(js.as[ImdbWire.Suggestions])

  private def directorsIn(answer: ImdbWire.Suggestions): Seq[String] =
    answer.d.getOrElse(Nil).flatMap { entry =>
      for {
        id   <- entry.id if id.startsWith("nm")
        role <- entry.role if DirectingRole.matches(role)
        name <- entry.title.map(_.trim) if name.nonEmpty
      } yield name
    }.distinct
  private val DirectingRole = """(?s)Director\b.*""".r

  /** How many of IMDb's movie suggestions the identity resolver follows — the old pipeline's director rung read as many. */
  val SuggestedMovies = 5
  /** The ids of IMDb's first [[SuggestedMovies]] movie suggestions, in its order. */
  private[services] def suggested(movies: Seq[Suggestion]): Seq[ImdbId] = movies.map(_.id).distinct.take(SuggestedMovies)

  /** Full IMDb record consumed by the IMDb enrichment stage: rating plus the
   *  content fields that fill `SourceData(Imdb)` (synopsis, director, cast,
   *  …). Returned by `details(imdbId)` in one GraphQL round-trip. */
  case class Details(
    rating:         Option[Double],
    title:          Option[String],
    originalTitle:  Option[String],
    director:       Seq[String],
    cast:           Seq[String],
    runtimeMinutes: Option[Int],
    releaseYear:    Option[Int],
    countries:      Seq[String],
    posterUrl:      Option[String]
  )
}
