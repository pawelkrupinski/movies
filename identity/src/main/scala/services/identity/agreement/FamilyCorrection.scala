package services.identity.agreement

import models.TmdbId
import scala.collection.mutable

import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, Dependency, Question, VoterFamily}

/** The FAMILIES' evidence against a film the MODEL took ([[CorrectionReading]], [[Correction.Families]]), asked only of
 *  a take another kind of evidence questions — and what it decides with the posters' veto and the venues' programmes
 *  ([[Correction.decide]]). Read over what the reading holds, by its `records` ([[CorrectionRecords]]): each family's
 *  verdict on the listings ([[CorrectionKeySource.Verdict]]), TMDB's finds of the IMDb ids they take, the films named
 *  and the cluster's candidates, and the question memory's say; the family whose site `listedOn` lists the programmes
 *  is no second kind of evidence beside them. */
private[agreement] final class FamilyCorrection(records: CorrectionRecords) {
  /** What the evidence against the take `model` decides ([[Correction.decide]]): (a) the posters' veto (`vetoed`: the
   *  candidate a venue poster matches, with its bits), (e) the record the venues' programmes list (`programme`) and (b)
   *  the families — asked only when the posters `questioned` the take or a programme contradicts it. */
  def decided(digested: AgreementEvidence.Cluster, model: TmdbId, families: Seq[VoterFamily], listedOn: Option[VoterFamily],
              against: FamilyCorrection.Evidence, reads: mutable.Map[Dependency, Long], asked: mutable.Set[Question]): Option[Correction.Outcome] = {
    import against.{vetoed, questioned, programme}
    records.source(model).flatMap { modelRecord =>
      val listings = digested.listings
      // the TMDB films the take's evidence reaches besides it: what a family's or the programme's record is matched to
      lazy val reached = (vetoed.map(_._1).toSeq ++ records.candidatesOf(digested)).distinct.filter(_ != model)
      val against = if (programme.isEmpty && !questioned) None
        // beside the programmes, the family whose site lists them is no second kind of evidence: its take is not counted
        else familiesAgainst(listings, model, modelRecord, families, reached, programme.flatMap(_ => listedOn), reads, asked).answered.flatten
      val contradictions = programme.toSeq.map { record =>
        // the TMDB film the programme's record is: one the other evidence or the cluster's own candidates reach
        val same = records.sameFilm(record, (reached ++ against.map(_._1)).distinct)
        Correction.Against(Correction.Filmweb, same.headOption.filter(_ => same.sizeIs == 1),
          s"the venues' Filmweb programmes list ${record.film.titled} on their days")
      } ++ vetoed.toSeq.map { case (other, bits) =>
        Correction.Against(Correction.Poster, Some(other), s"a venue poster matches ${records.title(other)} ($bits bits), not the take")
      } ++ against.toSeq.map { case (other, says) => Correction.Against(Correction.Families, Some(other), says.replace(s"tmdb $other", records.title(other))) }
      Correction.decide(records.title(model), contradictions, records.sharesDirector(_, model))
    }
  }


  /** The film more of the families take than take the model's, by its TMDB id — a pick's TMDB or IMDb id, else the one
   *  film of `reached` its record is by its facts — with what they say, `uncounted`'s take aside; `Unknown` while a
   *  family's question, or TMDB's find of a taken IMDb id, is not answered yet — and not attempted: a family attempted and
   *  not answered is left out as no verdict, as a settled cluster leaves it (the settle rule). */
  private def familiesAgainst(listings: Seq[Listing], model: TmdbId, modelRecord: SourceRecord, families: Seq[VoterFamily],
                              reached: => Seq[TmdbId], uncounted: Option[VoterFamily], reads: mutable.Map[Dependency, Long],
                              asked: mutable.Set[Question]): Answer[Option[(TmdbId, String)]] = {
    val held  = records.held
    val keys  = families.map(CorrectionKeySource.Verdict(listings, _))
    held.hold(keys)
    val read  = Noted.all(keys.map(held(_)))
    val (verdicts, gaps) = (read.value, read.asked)
    reads ++= read.reads
    asked ++= gaps
    if (verdicts.contains(Answer.Unknown) && !records.held.allTried(gaps)) Answer.Unknown
    else {
      val mapped = verdicts.flatMap(_.answered).flatMap(_.pick).filterNot(pick => uncounted.contains(pick.family))
        .map(pick => pick -> pickedFilm(pick, reached, asked))
      if (mapped.exists(_._2 == Answer.Unknown)) Answer.Unknown
      else Answer.Known(outvoting(mapped, model, modelRecord))
    }
  }

  /** The TMDB film a family's `pick` is: its record's TMDB or IMDb id ([[AgreementEvidence.filmNamed]]) — a record
   *  linking none (Filmweb's) the one film the take's evidence reaches (`reached`) that its facts are. */
  private def pickedFilm(pick: FamilyPick, reached: => Seq[TmdbId], asked: mutable.Set[Question]): Answer[Option[TmdbId]] =
    records.tmdbFilmOf(pick.record.tmdb, pick.record.imdb, asked) match {
      case Answer.Known(None) => Answer.Known(records.sameFilm(pick.record, reached) match {
        case Seq(one) => Some(one)
        case _        => None
      })
      case found => found
    }

  /** The film more families take (`mapped`: each pick with its TMDB film) than take the model's, alone at that count —
   *  with what they say. */
  private def outvoting(mapped: Seq[(FamilyPick, Answer[Option[TmdbId]])], model: TmdbId, modelRecord: SourceRecord): Option[(TmdbId, String)] = {
    val forModel = mapped.collect { case (pick, id) if id.answered.flatten.contains(model) || SameFilm.sameFilm(pick.record, modelRecord) => pick.family }
    val others   = othersTaken(mapped, model, forModel)
    others.headOption.filter { case (_, takers) => takers.size > forModel.size && !others.drop(1).exists(_._2.size == takers.size) }
      .map { case (id, takers) =>
        id -> (s"${takers.map(_.label).sorted.mkString(", ")} take tmdb $id" +
          (if (forModel.isEmpty) ", none the take" else s", ${forModel.map(_.label).sorted.mkString(", ")} the take"))
      }
  }

  /** The films other than `model` the families not taking it (`forModel` aside) take, each with its takers, most taken
   *  first. */
  private def othersTaken(mapped: Seq[(FamilyPick, Answer[Option[TmdbId]])], model: TmdbId, forModel: Seq[VoterFamily]): Seq[(TmdbId, Seq[VoterFamily])] =
    mapped.collect { case (pick, Answer.Known(Some(id))) if id != model && !forModel.contains(pick.family) => id -> pick.family }
      .groupMap(_._1)(_._2).toSeq.sortBy { case (id, takers) => (-takers.size, id) }
}

private[agreement] object FamilyCorrection {
  /** What the other kinds of evidence came to: the posters' veto (`vetoed`: the candidate a venue poster matches, with
   *  its bits) and whether they `questioned` the take, and the record the venues' programmes list (`programme`). */
  final case class Evidence(vetoed: Option[(TmdbId, Int)], questioned: Boolean, programme: Option[SourceRecord])
}
