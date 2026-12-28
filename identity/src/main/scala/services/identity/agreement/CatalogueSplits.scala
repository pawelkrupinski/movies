package services.identity.agreement

import services.identity.agreement.SuspectTakes.Take
import services.identity.vocabulary.CatalogueId

/**
 * CATALOGUE SPLITS: one catalogue id whose listings were taken as two films. A catalogue names one film by one id
 * ([[CatalogueId]]), so one side is wrong — or the feed filed a namesake under the id and copied its facts with it,
 * which then read as the listing's own evidence. Measured on the prod mirrors 2026-10-21: one Webedia id taken as
 * Kästner's 1931 "Emil und die Detektive" and as the 2026 film (DE ×134), as two "Sentido y sensibilidad" (ES ×83, 1995
 * and 2026) and two "La invitación" (×14). A finding about the recording's data for a person to triage (the Identity
 * findings report), never a veto: which side is wrong is the judge's call.
 *
 * Box offices' own ids are scoped by their venue already ([[CatalogueSources.BoxOfficeOwn]]), so their per-venue numbering
 * meeting by coincidence is no split.
 */
object CatalogueSplits {

  /** The takes of `film` under `id` — `listings` of them — beside `others`, every other film its listings were taken as
   *  with how many, most first. */
  final case class Split(id: CatalogueId, film: String, title: String, takes: Seq[Take], others: Seq[(String, Int)]) {
    def venues: Seq[String]  = takes.map(_.listing.venue).distinct.sorted
    def rawTitles: Seq[String] = takes.map(_.listing.rawTitle).distinct.sorted
    def why: String =
      s"${id.source} ${id.id} also names ${others.map((f, n) => s"$f (${listings(n)})").mkString(", ")}; this film ${listings(takes.size)}"
  }

  private def listings(n: Int) = if n == 1 then "1 listing" else s"$n listings"

  /** Every film a catalogue id's listings were taken as, where they were taken as at least two: one [[Split]] per (id,
   *  film), each listing counted once. */
  def of(takes: Seq[Take]): Seq[Split] =
    takes.distinctBy(_.listing.key).flatMap(t => t.listing.catalogueIds.map(_ -> t)).groupMap(_._1)(_._2).toSeq
      .sortBy(_._1.key).flatMap((id, carrying) => splitsOf(id, carrying))

  /** `id`'s splits: one per film the takes `carrying` it were taken as, most taken first -- none where they were taken
   *  as one film. */
  private def splitsOf(id: CatalogueId, carrying: Seq[Take]): Seq[Split] = {
    val byFilm = carrying.groupBy(_.film)
    if byFilm.sizeIs < 2 then Nil
    else byFilm.toSeq.sortBy { case (film, ts) => (-ts.size, film) }.collect { case (film, ts @ (first +: _)) =>
      Split(id, film, first.record.title + first.record.year.fold("")(y => s" ($y)"), ts,
        byFilm.removed(film).toSeq.map((f, o) => f -> o.size).sortBy { case (f, n) => (-n, f) })
    }
  }
}
