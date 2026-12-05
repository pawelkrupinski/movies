package tools

import modules.wiring.WorkerWiring
import services.identity.vocabulary.Question

/**
 * A replay whose world is its recording (R1, the owner, 2026-12-04: every wait ends): every question had its one try
 * when the recording was made, and one it holds no answer to is given up on, never waited on (RecordedCorpus.settled).
 * A replay runs no TaskWorker, so read through the question memory as production reads it, the agreement's questions
 * would never be asked again and every take touching one would wait for good -- no film at all. The fixture boots
 * (FixtureTestWiring) and every archive replay (ArchiveReplayWiring: the convergence legs, hermetic and recording -- a
 * recording's world is the recording it makes, each gap asked live once -- and through it FetchReplayWiring's hard
 * clusters and query coverage gate) share it.
 * A question given up on is still asked again on its backoff, so a replay of a TMDB outage still recovers.
 */
trait RecordedWorld extends WorkerWiring {
  override protected def questionAttempted: Question => Boolean = RecordedCorpus.settled
  override protected def questionGivenUp: Question => Boolean   = RecordedCorpus.settled
  override protected def identityLiveAsks: services.lookupfill.LiveAsks =
    services.lookupfill.LiveAsks.remembered(identityQuestionMemory, RecordedCorpus.settled)
}
