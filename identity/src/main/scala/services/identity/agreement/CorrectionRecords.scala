package services.identity.agreement

import models.{ImdbId, TmdbId}
import scala.collection.mutable

import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, Dependency, Question}

/** TMDB's records and searches as one reading of a model take's correction reads them ([[CorrectionReading]]): each kind
 *  of evidence against the take — the relay, the posters, the families — names its films by TMDB id, and reads their
 *  records, titles and directors here, the films its titles' searches find, and the cluster's candidates. Read over what
 *  the reading holds (`held`, [[HeldAnswers]]): each record and search a key of the venues' lookups or TMDB's
 *  ([[HeldLookups]]; TMDB's none where the stage reads no TMDB, `readsTmdb`), the candidates a key of the correction's
 *  reading ([[CorrectionKeySource.Candidates]]) -- each noted in `receipt` as reading it afresh notes it. Whether a read met
 *  an answer not given yet ([[blind]]): the correction that met one is read again rather than kept. */
private[agreement] final class CorrectionRecords(val held: HeldAnswers, readsTmdb: AgreementEvidence.Tmdb, receipt: mutable.Map[Dependency, Long]) {
  private val venues = new HeldLookups(held, Dependency.Via.Venues, receipt)
  /** TMDB's lookups as the reading holds them: none where the stage reads no TMDB. */
  val tmdb: Option[HeldLookups] = Option.when(readsTmdb == AgreementEvidence.Tmdb.Present)(new HeldLookups(held, Dependency.Via.Tmdb, receipt))

  private var blindRead = false
  /** Did a read of TMDB's answers meet one not answered yet — a search, a record, the candidates' — as it read them? */
  def blind: Boolean = blindRead

  /** The records of `ids`, held a round at once: what a reading about to read each of them holds first, so it reads
   *  them in one round, not one a round. */
  def hold(ids: Seq[TmdbId]): Unit = {
    val vias = Dependency.Via.Venues +: tmdb.map(_ => Dependency.Via.Tmdb).toSeq
    held.hold(ids.flatMap(id => vias.map(HeldLookups.Record(_, id))))
  }

  /** Those of `among` whose TMDB record is the film `other` is ([[SameFilm.sameFilm]]), their records read in one round. */
  def sameFilm(other: SourceRecord, among: Seq[TmdbId]): Seq[TmdbId] = {
    hold(among)
    among.filter(id => source(id).exists(SameFilm.sameFilm(other, _)))
  }

  /** TMDB's record of `id`, as the venues' lookups or TMDB's hold it: both held in one round. */
  def record(id: TmdbId): Option[Film] = {
    hold(Seq(id))
    venues.film(id).answered.flatten.orElse(tmdb.flatMap(_.film(id).answered.flatten))
  }

  /** TMDB's record of `id` as TMDB's lookups hold it alone: none where the stage reads no TMDB. */
  def tmdbRecord(id: TmdbId): Option[Film] = tmdb.flatMap(_.record(id).answered.flatten)

  /** `listing`'s venue page as the venues' lookups hold it, in no receipt -- all of `listings`' held in one round. */
  def pageOf(listings: Seq[Listing])(listing: Listing): Option[services.identity.vocabulary.DetailFacts] = {
    held.hold(listings.map(HeldLookups.Page(Dependency.Via.Venues, _)))
    held(HeldLookups.Page(Dependency.Via.Venues, listing)).answered.flatten
  }

  /** Has `question` been attempted: the question memory's say ([[HeldAnswers.Attempted]]). */
  def attempted(question: Question): Boolean = held(HeldAnswers.Attempted(question))

  /** The TMDB film a family's record names, as the correction's rounds hold it ([[AgreementEvidence.filmNamed]]). */
  def tmdbFilmOf(tmdbId: Option[TmdbId], imdb: Option[ImdbId], finding: mutable.Set[Question]): Answer[Option[TmdbId]] =
    AgreementEvidence.filmNamed(held)(tmdbId, imdb, finding)

  /** TMDB's record of `id` ([[record]]) — one not answered yet met [[blind]]. */
  def named(id: TmdbId): Option[Film] = {
    val found = record(id)
    if found.isEmpty && tmdb.getOrElse(venues).film(id) == Answer.Unknown then blindRead = true
    found
  }

  /** Is TMDB's record of `id` known ([[named]])? A take whose own record is not is corrected by nothing. */
  def known(id: TmdbId): Boolean = named(id).isDefined

  /** TMDB's record of `id` ([[named]]) as a family's record is compared with it. */
  def source(id: TmdbId): Option[SourceRecord] = named(id).map(SourceRecord.ofTmdb(id, _))

  /** `id`'s title as its record names it, else `tmdb <id>`. */
  def title(id: TmdbId): String = record(id).fold(s"tmdb $id")(_.titled)

  /** Does another database's `other` record contradict the take `model`'s by its facts ([[Correction.contradicts]])? */
  def contradicts(other: SourceRecord, model: TmdbId): Boolean = record(model).exists(Correction.contradicts(other.film, _))

  /** Do `other` and the take `model` share a director ([[Correction.shareDirector]])? `Unknown` where either record credits
   *  none, or is not known. */
  def sharesDirector(other: TmdbId, model: TmdbId): DirectorOverlap =
    named(other).flatMap(o => record(model).map(film => Correction.shareDirector(o.directors.getOrElse(Nil), film.directors.getOrElse(Nil))))
      .getOrElse(DirectorOverlap.Unknown)

  /** The TMDB films the `listings`' own title searches find ([[AgreementCandidates.titledFilms]]), the searches held in one round: none
   *  while one of them has no answer, which met [[blind]]. */
  def titledFilms(listings: Seq[Listing]): Seq[TmdbId] = tmdb.fold(Seq.empty[TmdbId]) { lookups =>
    lookups.prefetch(AgreementCandidates.titleQueries(listings), Nil, Nil)
    val titled = AgreementCandidates.titledFilms(lookups.candidates, listings)
    if titled.blind then blindRead = true
    titled.films
  }

  /** The TMDB films the cluster's own evidence reaches, none denied ([[ClusterCandidates.read]]), what they
   *  read noted in the receipt: read blind, they met [[blind]]. */
  def candidatesOf(cluster: AgreementEvidence.Cluster): Seq[TmdbId] = {
    val read = held(CorrectionKeySource.Candidates(cluster))
    receipt ++= read.reads
    if read.blindAt.isDefined then blindRead = true
    read.films
  }
}
