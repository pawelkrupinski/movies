package services.movies

/**
 * What a [[MongoMovieChangeFeed]] is configured with beyond the store it watches: where its resume token is kept, its
 * metrics, its backpressure window and its debounce. Every field defaults to the unconfigured case (web /debug, tests).
 *
 * @param resumeTokens where the change-stream resume token is kept, so the shared cursor reopens
 *        (after a terminal error or a WORKER RESTART) from where it left off — replaying events that
 *        landed while this process was down, closing the gap the consumers' periodic backstops exist
 *        for. The WORKER (the durable read-model / cache mirror) passes its database's store; web
 *        /debug keeps none, so its ephemeral cursor position cannot clobber the worker's token.
 * @param changeStreamMetrics the `movies` cursor's events by op and update-field kind. Noop for
 *        web/tests; the worker injects the Prometheus-backed sink so /metrics carries them.
 * @param screeningsMetrics what the SCREENINGS cursor's apply does — its events, and the ones it
 *        coalesced away. Separate from `changeStreamMetrics` because they are two streams answering
 *        two questions; the worker satisfies both with one object. See [[ScreeningsMetrics]].
 * @param slotsMetrics the same for the SLOTS cursor, counted under its own collection label.
 * @param changeDemandWindow how far each cursor may run ahead of the apply thread. Injected only so
 *        a spec can prove the bound with a handful of writes; production never passes it.
 * @param changeDebounce how long a change waits for the rest of its film's burst before the film is
 *        re-read — see [[MovieChangeStream.Debounce]]. The worker passes its country's; None re-reads at once.
 */
final case class ChangeFeedOptions(
  resumeTokens:        ResumeTokenStore                    = ResumeTokenStore.Ephemeral,
  changeStreamMetrics: ChangeStreamMetrics                 = ChangeStreamMetrics.noop,
  screeningsMetrics:   ScreeningsMetrics                   = ScreeningsMetrics.noop,
  slotsMetrics:        SideCollectionChangeMetrics         = SideCollectionChangeMetrics.noop,
  changeDemandWindow:  Int                                 = ChangeStreamDemand.DefaultWindow,
  changeDebounce:      Option[MovieChangeStream.Debounce]  = None
) {
  /** The `movies` cursor's resume token, on this configuration's store. */
  def moviesResumeToken(stopwatch: tools.Stopwatch): ChangeStreamResumeToken = new ChangeStreamResumeToken(ChangeStreamId("movies"), resumeTokens, stopwatch)
}
