package services.cinemas.common

import org.jsoup.nodes.Document

import tools.HttpFetch

/**
 * A [[DetailEnricher]] whose film detail is its page, read through `http` and parsed by `detailParser`: a transient
 * failure is none (the task stays stale and retries), a durable 404/410 escapes so the film is stamped instead of
 * retried every tick ([[DetailFetchOutcome.page]]).
 */
trait PageDetails extends DetailEnricher {
  protected def http: HttpFetch
  protected def detailParser: String => FilmDetail
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = DetailFetchOutcome.page(http, ref).map(detailParser)
}

/** [[PageDetails]] for a parser that reads the page as a Jsoup document based at its own URL ([[DetailFetchOutcome.document]]). */
trait DocumentDetails extends DetailEnricher {
  protected def http: HttpFetch
  protected def detailParser: Document => FilmDetail
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = DetailFetchOutcome.document(http, ref).map(detailParser)
}
