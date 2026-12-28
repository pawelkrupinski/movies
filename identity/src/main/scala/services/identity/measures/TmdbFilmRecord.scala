package services.identity.measures


import models.ImdbId
import play.api.libs.json.{JsPath, JsResultException, JsValue, JsonValidationError}
import services.identity.measures.TmdbFilmRecordWire.Answer
import services.identity.vocabulary.{FilmCast, ProseWords}

/**
 * TMDB's record of one film, as the identity measures read it, from every answer TMDB gave about
 * it: the deployment-language `/movie/{id}?append_to_response=credits,…` (title, credits) and the
 * en-US `/movie/{id}?append_to_response=alternative_titles`. ONE parser: the calibration reads the
 * recorded trees through it and the resolver's lookups read live (or replayed) answers through it,
 * so the fitted weights and the scored values are one definition. The answers decode into
 * [[TmdbFilmRecordWire]]'s shapes, which this maps to the [[Film]].
 */
object TmdbFilmRecord {

  /** The film and its IMDb id, or `None` when no answer carries a title. A body a recorder
   *  wrapped as `{"text": …}` is unwrapped. */
  def parse(answers: Seq[JsValue]): Option[(Film, Option[ImdbId])] = parseDecoded(decoded(answers))

  /** [[parse]] of answers already decoded. */
  def parseDecoded(docs: Seq[Answer]): Option[(Film, Option[ImdbId])] = {
    val main = docs.filter(_.holdsTitle)
    main.headOption.map { first =>
      val localized = main.find(_.holdsCredits).getOrElse(first)
      val crew = docs.flatMap(d => d.crew.orElse(d.credits.flatMap(_.crew)).getOrElse(Nil))
      val directors = crew.filter(_.job.exists(DirectorJobs)).flatMap(_.name).distinct
      val hasCrew = docs.exists(d => d.holdsCrew || d.credits.exists(_.holdsCrew))
      val alternatives = main.flatMap(_.alternativeTitles) ++ main.flatMap(_.title)
      val title = localized.title.getOrElse(throw JsResultException(Seq(JsPath \ "title" -> Seq(JsonValidationError("error.expected.jsstring")))))
      val countries = main.flatMap(d => d.productionCountries ++ d.originCountry).distinct
      val imdbId = main.flatMap(_.imdbId).headOption
      // the localized answer's first: the cut the deployment's market screens, then the other translations' cuts
      val runtimes = TmdbFilmRecord.runtimes(main.flatMap(_.runtime))
      // each answer's releases as a cut-down record keeps them: its whole block read, or the fields a cut-down one filed
      val kept = main.map(d => d.releases.dates.fold(d.releases)(TmdbReleaseDates.kept))
      Film(
        title             = title,
        originalTitle     = localized.originalTitle,
        alternativeTitles = alternatives.distinct.filterNot(_ == title),
        year              = RecordValues.number(clients.TmdbJson.releaseYear(localized.releaseDate)),
        runtime           = RecordValues.number(runtimes.headOption),
        directors         = Option.when(hasCrew)(directors),
        countries         = if countries.isEmpty then None else RecordValues.countriesOf(countries),
        popularity        = main.flatMap(_.popularity).headOption,
        imdbNumber        = imdbId.fold(0)(IdentityMeasures.imdbNumber),
        released          = clients.TmdbJson.releaseDate(localized.releaseDate),
        releaseCountries  = kept.flatMap(_.countries).headOption,
        alternativeRuntimes = runtimes.drop(1),
        releases          = kept.flatMap(_.releases).headOption,
        taglineKey        = localized.tagline.fold(0)(Film.taglineKeyOf),
        certificates      = kept.flatMap(_.certificates).headOption,
        originalLanguage  = originalLanguage(main),
        genreBits         = genreBits(main),
        cast              = castOf(docs).flatMap(FilmCast.of)) -> imdbId
    }
  }

  /** The running times TMDB's answers about one film state, in the answers' order and each once: TMDB keeps a runtime per
   *  translation, so its localized and English answers can state different cuts (`Film.runtimes`). */
  def runtimes(stated: Seq[Int]): Seq[Int] = stated.filter(_ > 0).distinct

  /** The film's top-billed cast, the first [[TopBilled]] names in TMDB's billing order, from the localized response's
   *  `credits` block — `None` when no answer holds a cast: not fetched, or cut away by a store filing records before they
   *  kept it (`TmdbNormalizer.minimal`). An empty one is TMDB crediting nobody. */
  def cast(answers: Seq[JsValue]): Option[Seq[String]] = castOf(decoded(answers))

  /** [[cast]] of answers already decoded. */
  def castDecoded(answers: Seq[Answer]): Option[Seq[String]] = castOf(answers)

  private def castOf(docs: Seq[Answer]): Option[Seq[String]] =
    docs.flatMap(_.credits.flatMap(_.cast)).headOption.map(cast =>
      cast.sortBy(_.order.getOrElse(Int.MaxValue)).flatMap(_.name).map(_.trim).filter(_.nonEmpty).take(TopBilled))

  /** The words the film's overviews capitalise ([[ProseWords.ofDescription]]) — every answer's, the localized and the
   *  English: a Polish film's English overview may be the only one TMDB has. Read off an answer's `overview`, or the
   *  words a cut-down record keeps of it ([[OverviewWords]], `TmdbNormalizer.minimal`). `None` when no answer holds either:
   *  not fetched, or filed before records kept them. */
  def overview(answers: Seq[JsValue]): Option[ProseWords] = overviewDecoded(decoded(answers))

  /** [[overview]] of answers already decoded. */
  def overviewDecoded(answers: Seq[Answer]): Option[ProseWords] = {
    val read = answers.flatMap(d => d.overviewWords.map(ProseWords.ofHashes).orElse(d.overview.map(text => ProseWords.ofDescription(Seq(text)))))
    Option.when(read.nonEmpty)(read.foldLeft(ProseWords.None)(_ ++ _))
  }

  /** The field a cut-down record (`TmdbNormalizer.minimal`) keeps of TMDB's `overview`: its words' hashes
   *  ([[ProseWords.hashes]]), never the text. */
  val OverviewWords = "overview_words"

  /** The answers as their wire shape, a body a recorder wrapped as `{"text": …}` unwrapped ([[TmdbFilmRecordWire]]). */
  private def decoded(answers: Seq[JsValue]): Seq[Answer] = answers.map(_.as[Answer])

  /** TMDB's `original_language` of the film, off the first answer stating one, shared ([[RecordValues.language]]). */
  private def originalLanguage(answers: Seq[Answer]): Option[String] =
    answers.flatMap(_.originalLanguage).map(_.trim).find(_.nonEmpty).flatMap(RecordValues.language)

  /** TMDB's `genres` of the film, off the first answer stating them, as [[Film.genreBits]]; 0 when none does. */
  private def genreBits(answers: Seq[Answer]): Int =
    answers.flatMap(_.genres).find(_.nonEmpty).fold(0)(genres => Film.genreBitsOf(genres.flatten))

  /** How many of a film's cast count as its top-billed: as many as the offline measure read (2026-10-06). */
  val TopBilled = 10

  /** The field a cut-down record (`TmdbNormalizer.minimal`) keeps of TMDB's `release_dates` block: [[TmdbReleaseDates.releaseCountries]]. */
  val ReleaseCountries = "release_countries"

  /** The field a cut-down record (`TmdbNormalizer.minimal`) keeps of TMDB's `release_dates` block's certificates
   *  ([[Certificates.ofReleaseDates]]). */
  val CertificatesField = "certificates"

  /** The field a cut-down record (`TmdbNormalizer.minimal`) keeps of TMDB's `release_dates` block's dates: [[TmdbReleaseDates.releases]]. */
  val Releases = "releases"

  /** One dated cinema release of a film: its country (ISO-3166-1), its year, and whether its note names an edition. */
  final case class Release(country: String, year: Int, kind: Release.Kind) {
    def edition: Boolean = kind == Release.Kind.Edition
    def code: String     = s"$country$year${if edition then 'E' else '-'}"
  }
  object Release {
    /** What a release's note says it is: an ordinary screening, or an edition (a cut, a restoration). */
    enum Kind derives CanEqual { case Screening, Edition }

    /** The releases [[TmdbReleaseDates.releases]] ran together. */
    def all(codes: String): Seq[Release] = codes.grouped(7).filter(_.length == 7).flatMap(code =>
      code.substring(2, 6).toIntOption.map(Release(code.take(2), _, (if code(6) == 'E' then Release.Kind.Edition else Release.Kind.Screening)))).toSeq
  }

  /** The crew jobs a film's record reads as its directors — and so the jobs the normalized store's
   *  cut-down responses keep (`TmdbNormalizer.minimal`): the two must name the same crew. Co-directors
   *  are directors to the venues that credit them ("Vincent. Legenda oceanu": Reza Memari directs,
   *  Pavel Hrubos and Steven Majaury co-direct), so a listing naming only them is not another film. A filmed
   *  stage production's stage director is who the venues credit ("Fallen Angels by Noël Coward": Scott
   *  Ellis, while TMDB's Director is Annette Jolles, who directed the filming). */
  val DirectorJobs: Set[String] = clients.TmdbJson.Director + "Co-Director" + "Stage Director"
}
