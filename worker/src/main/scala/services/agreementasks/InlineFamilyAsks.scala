package services.agreementasks

import services.identity.vocabulary.Question

/** The agreement's [[services.identity.agreement.AgreementStage.AskNow]]: a new cluster's family questions, each asked
 *  through `asker` — as the queue asks it — on `pool` at once, waited on for at most `within`, each timed to `metrics`
 *  ([[AgreementQuestionMetrics.inlineAsk]]: its wait for the pool, then the ask). One still out by then is
 *  filed when it comes and asks for a projection, as on the queue; the queue holds it too, and skips it once it is
 *  filed. A failure is remembered by the asker, as on the queue, and asked again once its wait ends; one still inside
 *  its wait is not asked. */
final class InlineFamilyAsks(asker: AgreementAsker, pool: java.util.concurrent.ExecutorService, stopwatch: tools.Stopwatch,
                             metrics: AgreementQuestionMetrics = AgreementQuestionMetrics.Silent)
    extends services.identity.agreement.AgreementStage.AskNow {
  override def timedBy: Option[tools.Stopwatch] = Some(stopwatch)
  def apply(questions: Set[Question], within: scala.concurrent.duration.FiniteDuration): Unit = {
    val started = stopwatch.start()
    val late    = new java.util.concurrent.atomic.AtomicBoolean(false)
    val asked = InlineFamilyAsks.families(questions).map { question =>
      val submitted = stopwatch.start()
      pool.submit(new Runnable {
        def run(): Unit = {
          val queued = submitted.seconds
          try { val _ = asker.ask(Seq(question), announce = late.get) } // a failure is the asker's to remember; the queue holds it too
          finally metrics.inlineAsk(question.family.label, queued, submitted.seconds - queued)
        }
      })
    }
    // A question out past the wait, or one whose ask threw, is the queue's: the wait is over either way.
    asked.foreach { future => val _ = scala.util.Try(future.get((within - started.elapsed).toNanos.max(0L), java.util.concurrent.TimeUnit.NANOSECONDS)) }
    late.set(true)
  }
}

object InlineFamilyAsks {
  /** The family questions among `questions`, in the order the set gives them: the only ones asked inline. */
  def families(questions: Set[Question]): Seq[Question.Family] = questions.toSeq.collect { case question: Question.Family => question }
}
