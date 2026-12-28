package services.identity.measures

import services.identity.measures.TmdbFilmRecordWire.{DatedRelease, ReleaseDates, Releases}
import services.titles.billing.DecorationWords

/** TMDB's `release_dates` block of a film, decoded ([[TmdbFilmRecordWire.ReleaseDates]]), as a film's record keeps it
 *  ([[kept]]): the countries it dates a release in, its cinema releases and its certificates, each one string -- what
 *  [[TmdbFilmRecord]] reads off a whole answer and `TmdbNormalizer.minimal` files on a cut-down one, one definition. */
object TmdbReleaseDates {

  /** The countries a `release_dates` block dates a release in, any kind of release, their ISO-3166-1 codes in order and
   *  run together ("ATDEPL"): all the release veto reads of the block (`Film.releasedIn`), never the dates. */
  def releaseCountries(block: ReleaseDates): String =
    datedByCountry(block).collect { case (country, dates) if dates.nonEmpty && country.length == 2 => country }.distinct.sorted.mkString

  /** Each result of a `release_dates` block that names its country: the country (ISO-3166-1, as TMDB spells it) and the
   *  releases the block dates there -- what [[releaseCountries]], [[releases]] and [[Certificates.ofReleaseDates]] read. */
  def datedByCountry(block: ReleaseDates): Seq[(String, Seq[DatedRelease])] =
    block.results.flatMap(result => result.country.map(_ -> result.releases))

  /** The cinema releases a `release_dates` block dates — premieres, limited and wide theatrical releases, the re-releases
   *  and editions among them (TMDB files "Apocalypse Now"'s 2019 Final Cut and 2001 Redux as dated releases of its one
   *  1979 record) — each as its country, its year and whether its note names an edition ([[TmdbFilmRecord.Release]]), run together in
   *  order ("GB1979-GB2019E"). Digital, physical and TV releases are no screening's. */
  def releases(block: ReleaseDates): String =
    datedByCountry(block).filter(_._1.length == 2).flatMap { case (country, dates) =>
      dates.filter(_.releaseType.exists(CinemaReleaseTypes))
        .flatMap(release => release.releaseDate.flatMap(_.take(4).toIntOption).map { year =>
          TmdbFilmRecord.Release(country, year, (if release.note.exists(note => DecorationWords.billsAnEdition(Seq(note), Nil)) then TmdbFilmRecord.Release.Kind.Edition else TmdbFilmRecord.Release.Kind.Screening))
        })
    }.distinct.sortBy(r => (r.country, r.year, r.kind.ordinal)).map(_.code).mkString

  /** TMDB's release types a cinema screens: 1 premiere, 2 limited theatrical, 3 theatrical. */
  private val CinemaReleaseTypes = Set(1, 2, 3)

  /** What a film's record keeps of the block, the three fields a cut-down record files in its place
   *  ([[TmdbFilmRecord.ReleaseCountries]], [[TmdbFilmRecord.Releases]], [[TmdbFilmRecord.CertificatesField]]). */
  def kept(block: ReleaseDates): Releases =
    Releases(None, Some(releaseCountries(block)), Some(releases(block)), Certificates.ofReleaseDates(block))
}
