package services.identity.measures


import models.ImdbId
import com.fasterxml.jackson.core.JsonProcessingException
import play.api.libs.json.{JsValue, Json}
import services.identity.vocabulary.{FilmCast, ProseWords}
import services.titles.billing.DecorationWords

/**
 * TMDB's record of one film, as the identity measures read it, from every answer TMDB gave about
 * it: the deployment-language `/movie/{id}?append_to_response=credits,…` (title, credits) and the
 * en-US `/movie/{id}?append_to_response=alternative_titles`. ONE parser: the calibration reads the
 * recorded trees through it and the resolver's lookups read live (or replayed) answers through it,
 * so the fitted weights and the scored values are one definition.
 */
/** FROZEN copy of TmdbFilmRecord before its wire DTOs (deleted once the equivalence proof has run). */
object FrozenTmdbFilmRecord {

  /** The film and its IMDb id, or `None` when no answer carries a title. A body a recorder
   *  wrapped as `{"text": …}` is unwrapped. */
  def parse(answers: Seq[JsValue]): Option[(Film, Option[ImdbId])] = {
    val docs = unwrapped(answers)
    val main = docs.filter(d => (d \ "title").isDefined)
    main.headOption.flatMap { first =>
      val localized = main.find(d => (d \ "credits").isDefined).getOrElse(first)
      val crew = docs.flatMap(d => (d \ "crew").asOpt[Seq[JsValue]].orElse((d \ "credits" \ "crew").asOpt[Seq[JsValue]]).getOrElse(Nil))
      val directors = crew.filter(c => (c \ "job").asOpt[String].exists(DirectorJobs.contains)).flatMap(c => (c \ "name").asOpt[String]).distinct
      val hasCrew = docs.exists(d => (d \ "crew").isDefined || (d \ "credits" \ "crew").isDefined)
      val alternatives = main.flatMap(d => (d \ "alternative_titles" \ "titles").asOpt[Seq[JsValue]].getOrElse(Nil))
        .flatMap(t => (t \ "title").asOpt[String]) ++ main.flatMap(d => (d \ "title").asOpt[String])
      val title = (localized \ "title").as[String]
      val countries = main.flatMap(d => (d \ "production_countries").asOpt[Seq[JsValue]].getOrElse(Nil)
        .flatMap(c => (c \ "iso_3166_1").asOpt[String]) ++ (d \ "origin_country").asOpt[Seq[String]].getOrElse(Nil)).distinct
      val imdbId = main.flatMap(d => (d \ "imdb_id").asOpt[String]).find(_.nonEmpty).map(ImdbId(_))
      // the localized answer's first: the cut the deployment's market screens, then the other translations' cuts
      val runtimes = FrozenTmdbFilmRecord.runtimes(main.flatMap(d => (d \ "runtime").asOpt[Int]))
      Some(Film(
        title             = title,
        originalTitle     = (localized \ "original_title").asOpt[String],
        alternativeTitles = alternatives.distinct.filterNot(_ == title),
        year              = RecordValues.number(clients.TmdbJson.releaseYear((localized \ "release_date").asOpt[String])),
        runtime           = RecordValues.number(runtimes.headOption),
        directors         = Option.when(hasCrew)(directors),
        countries         = if (countries.isEmpty) None else RecordValues.countriesOf(countries),
        popularity        = main.flatMap(d => (d \ "popularity").asOpt[Double]).headOption,
        imdbNumber        = imdbId.fold(0)(IdentityMeasures.imdbNumber),
        released          = (localized \ "release_date").asOpt[String].filter(_.length >= 10).flatMap(d => tools.TimeValue.of(java.time.LocalDate.parse(d.take(10)))),
        releaseCountries  = main.flatMap(d => (d \ "release_dates").toOption.map(releaseCountries)
          .orElse((d \ ReleaseCountries).asOpt[String])).headOption,
        alternativeRuntimes = runtimes.drop(1),
        releases          = main.flatMap(d => (d \ "release_dates").toOption.map(releases).orElse((d \ Releases).asOpt[String])).headOption,
        taglineKey        = (localized \ "tagline").asOpt[String].fold(0)(Film.taglineKeyOf),
        certificates      = main.flatMap(d => (d \ "release_dates").toOption.map(ofReleaseDates)
          .getOrElse((d \ CertificatesField).asOpt[String])).headOption,
        originalLanguage  = originalLanguage(main),
        genreBits         = genreBits(main),
        cast              = cast(answers).flatMap(FilmCast.of)) -> imdbId)
    }
  }

  /** The running times TMDB's answers about one film state, in the answers' order and each once: TMDB keeps a runtime per
   *  translation, so its localized and English answers can state different cuts (`Film.runtimes`). */
  def runtimes(stated: Seq[Int]): Seq[Int] = stated.filter(_ > 0).distinct

  /** The film's top-billed cast, the first [[TopBilled]] names in TMDB's billing order, from the localized response's
   *  `credits` block — `None` when no answer holds a cast: not fetched, or cut away by a store filing records before they
   *  kept it (`TmdbNormalizer.minimal`). An empty one is TMDB crediting nobody. */
  def cast(answers: Seq[JsValue]): Option[Seq[String]] = {
    val docs = unwrapped(answers)
    docs.flatMap(d => (d \ "credits" \ "cast").asOpt[Seq[JsValue]]).headOption.map(cast =>
      cast.sortBy(c => (c \ "order").asOpt[Int].getOrElse(Int.MaxValue)).flatMap(c => (c \ "name").asOpt[String]).map(_.trim).filter(_.nonEmpty)
        .take(TopBilled))
  }

  /** The words the film's overviews capitalise ([[ProseWords.ofDescription]]) — every answer's, the localized and the
   *  English: a Polish film's English overview may be the only one TMDB has. Read off an answer's `overview`, or the
   *  words a cut-down record keeps of it ([[OverviewWords]], `TmdbNormalizer.minimal`). `None` when no answer holds either:
   *  not fetched, or filed before records kept them. */
  def overview(answers: Seq[JsValue]): Option[ProseWords] = {
    val docs = unwrapped(answers)
    val read = docs.flatMap(d => (d \ OverviewWords).asOpt[Seq[Int]].map(ProseWords.ofHashes)
      .orElse((d \ "overview").asOpt[String].map(text => ProseWords.ofDescription(Seq(text)))))
    Option.when(read.nonEmpty)(read.foldLeft(ProseWords.None)(_ ++ _))
  }

  /** The field a cut-down record (`TmdbNormalizer.minimal`) keeps of TMDB's `overview`: its words' hashes
   *  ([[ProseWords.hashes]]), never the text. */
  val OverviewWords = "overview_words"

  /** The answers, a body a recorder wrapped as `{"text": …}` unwrapped; a text that is not JSON (only the parser's own
   *  refusal, as tools.JsonText reads it -- named here, a tenth type would make this record a data bag) stays wrapped. */
  private def unwrapped(answers: Seq[JsValue]): Seq[JsValue] =
    answers.map(js => (js \ "text").asOpt[String].flatMap(text =>
      try Some(Json.parse(text)) catch { case _: JsonProcessingException => None }).getOrElse(js))

  /** TMDB's `original_language` of the film, off the first answer stating one, shared ([[RecordValues.language]]). */
  def originalLanguage(answers: Seq[JsValue]): Option[String] =
    unwrapped(answers).flatMap(d => (d \ "original_language").asOpt[String]).map(_.trim).find(_.nonEmpty).flatMap(RecordValues.language)

  /** TMDB's `genres` of the film, off the first answer stating them, as [[Film.genreBits]]; 0 when none does. */
  def genreBits(answers: Seq[JsValue]): Int =
    unwrapped(answers).flatMap(d => (d \ "genres").asOpt[Seq[JsValue]]).find(_.nonEmpty)
      .fold(0)(genres => Film.genreBitsOf(genres.flatMap(g => (g \ "id").asOpt[Int].map(TmdbGenreId(_)))))

  /** How many of a film's cast count as its top-billed: as many as the offline measure read (2026-10-06). */
  val TopBilled = 10

  /** The field a cut-down record (`TmdbNormalizer.minimal`) keeps of TMDB's `release_dates` block: [[releaseCountries]]. */
  val ReleaseCountries = "release_countries"

  /** The countries a `release_dates` block dates a release in, any kind of release, their ISO-3166-1 codes in order and
   *  run together ("ATDEPL"): all the release veto reads of the block (`Film.releasedIn`), never the dates. */
  def releaseCountries(block: JsValue): String =
    datedByCountry(block).collect { case (country, dates) if dates.nonEmpty && country.length == 2 => country }.distinct.sorted.mkString

  /** Each result of a `release_dates` block that names its country: the country (ISO-3166-1, as TMDB spells it) and the
   *  releases the block dates there -- what [[releaseCountries]], [[releases]] and [[ofReleaseDates]] read. */
  def datedByCountry(block: JsValue): Seq[(String, Seq[JsValue])] =
    (block \ "results").asOpt[Seq[JsValue]].getOrElse(Nil).flatMap(result =>
      (result \ "iso_3166_1").asOpt[String].map(_ -> (result \ "release_dates").asOpt[Seq[JsValue]].getOrElse(Nil)))

  /** The field a cut-down record (`TmdbNormalizer.minimal`) keeps of TMDB's `release_dates` block's certificates
   *  ([[ofReleaseDates]]). */
  val CertificatesField = "certificates"

  /** The field a cut-down record (`TmdbNormalizer.minimal`) keeps of TMDB's `release_dates` block's dates: [[releases]]. */
  val Releases = "releases"

  /** The cinema releases a `release_dates` block dates — premieres, limited and wide theatrical releases, the re-releases
   *  and editions among them (TMDB files "Apocalypse Now"'s 2019 Final Cut and 2001 Redux as dated releases of its one
   *  1979 record) — each as its country, its year and whether its note names an edition ([[Release]]), run together in
   *  order ("GB1979-GB2019E"). Digital, physical and TV releases are no screening's. */
  def releases(block: JsValue): String =
    datedByCountry(block).filter(_._1.length == 2).flatMap { case (country, dates) =>
      dates.filter(release => (release \ "type").asOpt[Int].exists(CinemaReleaseTypes))
        .flatMap(release => (release \ "release_date").asOpt[String].flatMap(_.take(4).toIntOption).map { year =>
          TmdbFilmRecord.Release(country, year, (if ((release \ "note").asOpt[String].exists(note => DecorationWords.billsAnEdition(Seq(note), Nil))) TmdbFilmRecord.Release.Kind.Edition else TmdbFilmRecord.Release.Kind.Screening))
        })
    }.distinct.sortBy(r => (r.country, r.year, r.kind.ordinal)).map(_.code).mkString

  /** TMDB's release types a cinema screens: 1 premiere, 2 limited theatrical, 3 theatrical. */
  private val CinemaReleaseTypes = Set(1, 2, 3)

  /** The crew jobs a film's record reads as its directors — and so the jobs the normalized store's
   *  cut-down responses keep (`TmdbNormalizer.minimal`): the two must name the same crew. Co-directors
   *  are directors to the venues that credit them ("Vincent. Legenda oceanu": Reza Memari directs,
   *  Pavel Hrubos and Steven Majaury co-direct), so a listing naming only them is not another film. A filmed
   *  stage production's stage director is who the venues credit ("Fallen Angels by Noël Coward": Scott
   *  Ellis, while TMDB's Director is Annette Jolles, who directed the filming). */
  val DirectorJobs: Set[String] = TmdbFilmRecord.DirectorJobs

  /** Certificates.ofReleaseDates, frozen. */
  def ofReleaseDates(block: JsValue): Option[String] = {
    val kept = datedByCountry(block).flatMap { case (country, dates) =>
      Certificates.Ladders.get(country).flatMap { ladder =>
        dates.flatMap(r => (r \ "certification").asOpt[String])
          .flatMap(c => ladder.step(c).map(_ -> Certificates.normalised(c))).minByOption(_._1).map { case (_, c) => country -> c }
      }
    }.distinct.sortBy(_._1)
    Option.when(kept.nonEmpty)(kept.map { case (country, c) => s"$country=$c" }.mkString(","))
  }
}

