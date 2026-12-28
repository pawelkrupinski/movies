package services.sharecards

import models.CardId

import services.readmodel.{ReadModelReader, ShareCardRef}

/** Which films' share cards are live, as the read model says: what [[ShareCardJanitor]] never deletes. */
final class LiveShareCards(reader: ReadModelReader) {

  /** The live films. Which films are on screen takes a scan of every screenings id — a country's largest
   *  collection — so only the daily prune ([[PruneMode.Daily]]) pays for it. The budget pass protects every film with a
   *  card instead. */
  def read(mode: PruneMode): LiveShareCards.Films = {
    val refsRead     = reader.findAllShareCardRefsChecked().answered
    val screenedRead =
      if mode == PruneMode.Daily then reader.findAllScreeningRefsChecked().answered.map(_.iterator.map(_.filmId).toSet)
      else refsRead.map(LiveShareCards.withCards)
    LiveShareCards.films(refsRead, screenedRead)
  }
}

object LiveShareCards {
  /** The read model's card refs, the films on screen, whether both read complete, and the live films' card tokens. */
  final case class Films(refs: Seq[ShareCardRef], screened: Set[CardId], complete: Boolean, tokens: Set[String])

  /** The films whose document points at a card: what the budget pass protects, in place of the films on screen. */
  private[sharecards] def withCards(refs: Seq[ShareCardRef]): Set[CardId] = refs.iterator.filter(_.shareCard.nonEmpty).map(_.filmId).toSet

  /** The live films from what the two reads answered (None: that read failed or was incomplete). */
  private[sharecards] def films(refsRead: Option[Seq[ShareCardRef]], screenedRead: Option[Set[CardId]]): Films = {
    val refs     = refsRead.getOrElse(Seq.empty)
    val screened = screenedRead.getOrElse(Set.empty[CardId])
    Films(refs, screened, refsRead.isDefined && screenedRead.isDefined,
      refs.iterator.filter(ref => screened(ref.filmId)).map(ref => ShareCardFile.token(ref.filmId)).toSet)
  }
}
