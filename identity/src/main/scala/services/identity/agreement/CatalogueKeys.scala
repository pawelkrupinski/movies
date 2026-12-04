package services.identity.agreement

import services.identity.vocabulary.{Answer, CatalogueAnswers, CatalogueHit, CatalogueId, VoterFamily}

/** The catalogue's answers as a decision reads them in rounds ([[HeldAnswers]]). */
object CatalogueKeys {
  /** One catalogue answer ([[CatalogueAnswers]]). */
  sealed trait CatalogueKey[A] extends HeldAnswers.SnapshotKey[A] {
    def readFrom(catalogue: CatalogueAnswers): A
    private[agreement] final def readFrom(answers: AgreementSnapshot): A = readFrom(answers.catalogue)
  }
  /** The catalogue ids a venue's page links. */
  final case class Linked(page: String) extends CatalogueKey[Answer[Seq[CatalogueId]]] {
    def readFrom(catalogue: CatalogueAnswers): Answer[Seq[CatalogueId]] = catalogue.linked(page)
  }
  /** The films a catalogue id maps to. */
  final case class Mapped(id: CatalogueId) extends CatalogueKey[Answer[Seq[CatalogueHit]]] {
    def readFrom(catalogue: CatalogueAnswers): Answer[Seq[CatalogueHit]] = catalogue.mapped(id)
  }

  /** The catalogue's answers `held`, and the families' records and TMDB's finds a catalogue take reads beside them. */
  final class Held(held: HeldAnswers) {
    /** The pages' links and the ids' films held in one round each: read one by one, each unheld answer ends a round. */
    def holdLinked(pages: Seq[String]): Unit = held.hold(pages.map(Linked(_)))
    def holdMapped(ids: Seq[CatalogueId]): Unit = held.hold(ids.map(Mapped(_)))
    def linked(page: String): Answer[Seq[CatalogueId]]                      = held(Linked(page))
    def mapped(id: CatalogueId): Answer[Seq[CatalogueHit]]                  = held(Mapped(id))
    def record(family: VoterFamily, id: String): Answer[Option[SourceRecord]] = held(FamilyKeys.Record(family, id))
    def fresh(family: VoterFamily, question: String): Boolean               = held(FamilyKeys.Fresh(family, question))
    def found(imdb: String): Answer[Option[Int]]                            = held(HeldAnswers.Found(imdb))
  }

  /** What `decide` comes to over `catalogue`'s answers it reads, each read once ([[HeldAnswers.decided]]). */
  def decided[R](catalogue: CatalogueAnswers)(decide: Held => R): R =
    HeldAnswers.decided[CatalogueKey[?], R](_.readFrom(catalogue))(held => decide(new Held(held)))

  /** What `decide` comes to over the catalogue's, families' and finds' answers in `answers` it reads, each read once. */
  private[agreement] def decidedOver[R](answers: AgreementSnapshot)(decide: Held => R): R =
    HeldAnswers.decided[HeldAnswers.SnapshotKey[?], R](_.readFrom(answers))(held => decide(new Held(held)))
}
