package services.agreementasks

import services.tmdb.FamilyAnswerStore
import services.identity.vocabulary.VoterFamily
import tools.HttpStatusException

/** A film database family's answer to one of the agreement's family questions, asked of its source and filed in the
 *  family answer store: the asker's side of an [[AgreementQuestions]] task ([[AgreementAsker]]), and the fills' that ask
 *  the same questions inline. */
object FamilyAnswerFiling {
  /** The statuses that answer a question with nothing — a query the site refuses (Filmweb's 400 for an overlong title),
   *  a page that is not there — filed as such. */
  val NothingThere: Set[Int] = Set(400, 404, 410)

  /** `family`'s answer to `question` (`title|<text>`, `director|<name>`, `record|<id>`, `showing|<venue>`), asked of
   *  `source` and filed — saying whether the family answered or said there was nothing there. */
  def file(store: FamilyAnswerStore, family: VoterFamily, source: FamilySource, question: String): String =
    question.split("\\|", 2) match {
      case Array("title", text)    => filed(source.titled(text), Nil)(store.fileTitled(family, text, _))
      case Array("director", name) => filed(source.directedBy(name), Nil)(store.fileDirected(family, name, _))
      case Array("record", id)     => filed(source.record(id), None)(store.fileRecord(family, id, _))
      case Array("showing", venue) => filed(source.showing(venue), Nil)(store.fileShowing(family, venue, _))
      case _                       => throw new IllegalArgumentException(s"no such question: $question")
    }

  /** `read`'s answer filed by `store`, or `nothing` when the source says there is nothing there ([[NothingThere]]); which
   *  of the two it was is what is reported. */
  private def filed[A](read: => A, nothing: A)(store: A => Unit): String = {
    val (answer, outcome) =
      try (read, AgreementQuestionMetrics.Answered)
      catch { case e: HttpStatusException if NothingThere(e.code) => (nothing, AgreementQuestionMetrics.Nothing) }
    store(answer)
    outcome
  }
}
