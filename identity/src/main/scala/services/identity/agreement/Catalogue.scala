package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.SourceReliability.Trust
import services.identity.measures.{Listing, ListingShape, SourceReliability}
import services.identity.vocabulary.{Answer, CatalogueAnswers, CatalogueHit, CatalogueId, CatalogueQuestion, CatalogueSources, Question, VoterFamily}

/**
 * The film a cluster's own catalogue ids name ([[services.identity.vocabulary.CatalogueSources]]): the venue's exact naming of it in
 * another film database — Webedia's id, a Letterboxd, Rotten Tomatoes or IMDb link on its film page — mapped by
 * Wikidata's statement of the id (its item's TMDB and IMDb ids), else the source's own page, an IMDb id by TMDB's find.
 *
 * Taken DIRECTLY, not as one vote among the families': an id is no search, so it needs no quorum. Replayed on the
 * unmatched clusters (2026-10-05) as a vote — the agreement's `catalogue` corroboration of a family's pick of the item or
 * IMDb title — it completed one agreement (DE "Mein neues altes Ich", Wikidata's item); taken, it took that and DE "Die
 * Nibelungen - Teil 1: Siegfried" and "Camp der Verlorenen" too, none wrong. It is guarded only as an exact id must be:
 * every id the cluster carries names the same film (its item, TMDB and IMDb ids alike), the record of it — Wikidata's
 * item, or IMDb's title — exists and its year and director do not contradict a listing's own, or its venue page's
 * ([[Agreement.contradictedByTheListing]]: a venue linking the wrong film; US "A Night at the Opera", the Marx Brothers'
 * by its Flicks page, is left as the venue credits Edmund Goulding), and no listing bills several works. A feed's id
 * (Webedia's: a link [[SourceReliability]] trusts only to support) is the feed's link of a screening to its entry, and its
 * facts are that entry's own: they rule nothing out and confirm nothing, so the film needs corroboration they do not
 * enter ([[corroborated]]: a venue's own facts, or TMDB's search of the title picking it). A stage work's
 * title is no guard here, as it is for a search: an id names its record whatever the title ("Die Nibelungen" is Lang's
 * film by its Filmstarts id, not Wagner's opera).
 */
object Catalogue {

  /** A catalogue take: the TMDB film, else the fallback film it stands on (IMDb's title, else Wikidata's item), and the
   *  explanation line naming the id and the mapping. */
  final case class Taken(film: Option[Int], fallback: Option[(String, String)], title: Option[String], year: Option[Int], line: String)

  /** The one film the listings' catalogue ids name, as the id it is named by (the one stating its Wikidata item, where
   *  one does), whether a venue page linked it, and every hit. */
  final case class Named(id: CatalogueId, linked: Boolean, hit: CatalogueHit, hits: Seq[CatalogueHit]) {
    def item: Option[String] = hits.flatMap(_.item).headOption
    def tmdb: Option[Int]    = hits.flatMap(_.tmdb).headOption
    def imdb: Option[String] = hits.flatMap(_.imdb).headOption
  }

  /** The one film the listings' catalogue ids name — `Known(None)` when they carry no mappable id, or their ids name two
   *  films; `Unknown`, each open question noted in `asked`, while one is not answered yet — and not `attempted`: one
   *  attempted and not answered is read as naming nothing (the settle rule), and still asked. */
  def named(listings: Seq[Listing], catalogue: CatalogueAnswers, asked: mutable.Set[Question],
            attempted: Question => Boolean = _ => false): Answer[Option[Named]] =
    CatalogueKeys.decided(catalogue)(namedIn(listings, _, asked, attempted))

  /** [[named]] over the catalogue's answers `held`. */
  def namedIn(listings: Seq[Listing], held: CatalogueKeys.Held, asked: mutable.Set[Question], attempted: Question => Boolean): Answer[Option[Named]] =
    // no id and no page to link one: most clusters a catalogue take reads (DE 2026-12-04: 269 pages of 1113 takes a tick)
    if (listings.forall(listing => listing.catalogueIds.isEmpty && listing.page.isEmpty)) Answer.Known(None)
    else namedOver(listings, held, asked, attempted)

  /** [[namedIn]] of listings carrying a catalogue id or a page. */
  private def namedOver(listings: Seq[Listing], held: CatalogueKeys.Held, asked: mutable.Set[Question], attempted: Question => Boolean): Answer[Option[Named]] = {
    var open = false
    def known[A](answer: Answer[A], question: Question): Option[A] = Agreement.settledBy(attempted)(question, answer) match {
      case Answer.Known(value) => Some(value)
      case Answer.Unknown      => asked += question; open = true; None
      // attempted and not answered, or given up on: naming nothing, decided on, still asked on its backoff
      case Answer.Failed       => asked += question; None
    }
    // the ids each listing carries, then those its venue's page links (marked: the explanation says where it came from)
    val pages = listings.flatMap(_.page).distinct
    held.holdLinked(pages)
    val ids: Seq[(CatalogueId, Boolean)] = (listings.flatMap(_.catalogueIds).map(_ -> false) ++ pages.flatMap { page =>
      known(held.linked(page), Question.Catalogue(CatalogueQuestion.Page(page))).getOrElse(Nil).map(_ -> true)
    }).filter { case (id, _) => CatalogueSources.mappable(id) }.distinctBy(_._1)
    held.holdMapped(ids.map(_._1).filter(_.source != CatalogueSources.Imdb))
    val hits: Seq[(CatalogueId, Boolean, CatalogueHit)] = ids.flatMap { case (id, linked) =>
      if (id.source == CatalogueSources.Imdb) Seq((id, linked, CatalogueHit(None, None, Some(id.id), "TMDB's find")))
      else known(held.mapped(id), Question.Catalogue(CatalogueQuestion.Id(id))).getOrElse(Nil).map(hit => (id, linked, hit))
    }
    if (open) Answer.Unknown else Answer.Known(namedBy(hits))
  }

  /** The one film `hits` name, by the hit naming its item where one does; none where they name none, or two. */
  private def namedBy(hits: Seq[(CatalogueId, Boolean, CatalogueHit)]): Option[Named] =
    if (hits.isEmpty || !oneFilm(hits.map(_._3))) None
    else {
      val all  = hits.map(_._3)
      val item = all.flatMap(_.item).headOption
      val (id, linked, hit) = hits.find(_._3.item == item).getOrElse(hits.head)
      Some(Named(id, linked, hit, all))
    }

  /** What the cluster's catalogue ids name, to take: `Known(None)` for no take, `Unknown` while a question is open — each
   *  one noted in `asked`: a catalogue question, a family's record, TMDB's find of an IMDb id. `statedOf`: the listings with what their venue's own pages state — the year and director a record must
   *  not contradict (PL Kinoteka's "Czarne zombie" page credits Bedward's 2026 film, and links Corman's 1963 one).
   *  `titlePicks`: the films the listings' own titles pick, each search's most popular hit ([[AgreementStage]]), read
   *  only for a feed's id ([[fedOnly]]). A question `attempted` and not answered is read as none, and still asked. Over the
   *  catalogue's, the `families`' and TMDB's finds' answers `held`, read before it decides ([[CatalogueKeys.decidedOver]]). */
  def take(listings: Seq[Listing], statedOf: => Seq[Listing], held: CatalogueKeys.Held, families: Set[VoterFamily], titlePicks: () => Set[Int],
           asked: mutable.Set[Question], attempted: Question => Boolean): Answer[Option[Taken]] = {
    // read only where a catalogue id is named: a cluster of none states no page's facts to read
    lazy val stated = statedOf
    // a feed's ids alone, and nothing that could corroborate the film they name: no question worth asking
    if (uncorroborable(listings, stated, titlePicks)) Answer.Known(None)
    else namedIn(listings, held, asked, attempted).flatMap {
      case None => Answer.Known(None)
      case Some(_) if listings.exists(ListingShape.billsSeveral) => Answer.Known(None)
      case Some(film) =>
        // the record whose facts the listings must not contradict: Wikidata's item, else IMDb's title
        val record: Option[Answer[Option[SourceRecord]]] = film.item.filter(_ => families(VoterFamily.Wiki)).map(q => noted(VoterFamily.Wiki, q, held, asked, attempted))
          .orElse(film.imdb.filter(_ => families(VoterFamily.Imdb)).map(tt => noted(VoterFamily.Imdb, tt, held, asked, attempted)))
        record.fold[Answer[Option[Taken]]](Answer.Known(None))(_.flatMap {
          case None => Answer.Known(None)   // no film item, no IMDb title: nothing a card can stand on
          case Some(facts) if Agreement.contradictedByTheListing(stated, facts) => Answer.Known(None)
          case Some(facts) => takenOn(film, facts, listings, stated, held.found, titlePicks, asked, attempted)
        })
    }
  }

  /** What the catalogue's `film` takes on the record whose `facts` the listings do not contradict: its TMDB film, else the
   *  record it stands on. */
  private def takenOn(film: Named, facts: SourceRecord, listings: Seq[Listing], stated: Seq[Listing], tmdbOf: String => Answer[Option[Int]],
                      titlePicks: () => Set[Int], finding: mutable.Set[Question], attempted: Question => Boolean): Answer[Option[Taken]] = {
    val imdb = film.imdb.orElse(facts.crossIds.get("imdb"))
    // TMDB's own find of the IMDb id first: Wikidata's TMDB id can name a record TMDB since deleted or merged (DE
    // "Dann passiert das Leben": P4947 1517080, gone; TMDB finds its IMDb id as 1445025)
    val tmdb: Answer[Option[Int]] = imdb match {
      case Some(tt) => Agreement.tmdbFound(tmdbOf, tt, finding, attempted).failedAs(None)
      case None     => Answer.Known(film.tmdb.orElse(facts.crossIds.get("tmdb").flatMap(_.toIntOption)))
    }
    tmdb.map {
      case tmdbFilm if fedOnly(film, listings) && !corroborated(stated, facts, tmdbFilm, titlePicks) => None
      case tmdbFilm =>
        val stands = tmdbFilm.fold(imdb.map(VoterFamily.Imdb.database -> _).orElse(film.item.map(VoterFamily.Wiki.database -> _)))(_ => None)
        val as     = tmdbFilm.fold(stands.fold("no film")((source, at) => s"$source $at"))(tmdbId => s"TMDB $tmdbId")
        val line   = s"catalogue id ${film.id.source}:${film.id.id}${if (film.linked) " (linked from the venue's page)" else ""} → $as via ${film.hit.via}" +
          film.hit.item.fold("")(q => s" ($q)") + s" ${facts.film.titled}"
        Option.when(tmdbFilm.isDefined || stands.isDefined)(Taken(tmdbFilm, stands, Some(facts.film.title), facts.film.year, line))
    }
  }

  /** Is the film named only by catalogue ids that may not decide ([[SourceReliability.linkDecides]]: a feed's) — none the venue's
   *  page links, no other id of the cluster's? The feed's facts are that entry's own, so they cannot confirm it:
   *  agreeing with the record of the entry they were copied from, they say nothing of whether the feed linked the
   *  venue's film. */
  private def fedOnly(film: Named, listings: Seq[Listing]): Boolean =
    !film.linked && listings.flatMap(_.catalogueIds).filter(CatalogueSources.mappable).forall(id => !SourceReliability.linkDecides(id))

  /** Could nothing corroborate what the listings' ids name ([[corroborated]]): every id they carry a feed's, no venue page
   *  to link another, no listing whose venue states a year, and no title search picking a film? */
  private def uncorroborable(listings: Seq[Listing], stated: => Seq[Listing], titlePicks: () => Set[Int]): Boolean = {
    val ids = listings.iterator.flatMap(_.catalogueIds).filter(CatalogueSources.mappable)
    ids.hasNext && ids.forall(id => !SourceReliability.linkDecides(id)) && listings.forall(_.page.isEmpty) &&
      stated.forall(listing => SourceReliability.stated(listing, Trust.Decide).year.isEmpty) && titlePicks().isEmpty
  }

  /** Is a feed's film corroborated by evidence the feed did not copy from its own entry: a venue's own year and director
   *  crediting it ([[Agreement.listingVotes]] over the listings whose facts their venue states), or — its TMDB film —
   *  TMDB's search of the title picking it, the most popular of its namesakes ([[take]]'s `titlePicks`)? Measured on
   *  the unmatched clusters (2026-10-06): DE "Die Nibelungen - Teil 1: Siegfried", Lang's 1924 film, is the title's
   *  pick over Reinl's 1966 one and kept; "To The Bone", whose feed links Erin Li's 2014 short, is not — the title
   *  picks Noxon's 2017 feature. The model's own lean is no corroboration: it reads the feed's facts (it leans to the
   *  short). */
  private def corroborated(stated: Seq[Listing], facts: SourceRecord, tmdbFilm: Option[Int], titlePicks: () => Set[Int]): Boolean =
    Agreement.listingVotes(stated.map(SourceReliability.stated(_, Trust.Decide)), Seq(facts)).nonEmpty || tmdbFilm.exists(titlePicks().contains)

  /** Do the hits name one film: at most one Wikidata item, one TMDB id and one IMDb id among them? */
  private def oneFilm(hits: Seq[CatalogueHit]): Boolean =
    hits.flatMap(_.item).distinct.sizeIs <= 1 && hits.flatMap(_.tmdb).distinct.sizeIs <= 1 && hits.flatMap(_.imdb).distinct.sizeIs <= 1

  /** `family`'s record of `id`, a question noted when it is not answered yet, or stale — none once it was `attempted`. */
  private def noted(family: VoterFamily, id: String, held: CatalogueKeys.Held, asked: mutable.Set[Question], attempted: Question => Boolean): Answer[Option[SourceRecord]] = {
    val answer   = held.record(family, id)
    val question = Question.Family(family, s"record|$id")
    if (answer == Answer.Unknown || !held.fresh(family, s"record|$id")) asked += question
    Agreement.settledBy(attempted)(question, answer).failedAs(None)
  }
}
