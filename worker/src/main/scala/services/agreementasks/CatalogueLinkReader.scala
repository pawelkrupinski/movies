package services.agreementasks

import services.identity.*
import services.identity.vocabulary.{CatalogueId, CatalogueLinkPages, CatalogueLinks}
import tools.{HttpFetch, HttpRead, HttpStatusException, PageNotStored}

/** Reads a venue film page's catalogue links through the fetch its client scrapes with — `readers`, one per
 *  declaration; a page gone for good (404/410) or not stored (a [[tools.StoredOnlyFetch]]'s) links none, any other
 *  failure throws. */
final class CatalogueLinkReader(readers: Seq[(CatalogueLinkPages, HttpFetch)]) {
  val pages: Seq[CatalogueLinkPages] = readers.map(_._1)
  def links(page: String): Seq[CatalogueId] =
    CatalogueLinks.pagesOf(page, pages).flatMap(declared => readers.find(_._1 == declared)).fold(Seq.empty[CatalogueId]) { case (declared, fetch) =>
      try CatalogueLinks.of(HttpRead.page(fetch, declared.readAt(page)), declared.sources)
      catch { case e: RuntimeException if CatalogueLinkReader.unavailable(e) => Nil }
    }
}

object CatalogueLinkReader {
  /** A page that answers nothing more however often it is asked: gone for good, or not in the store. */
  def unavailable(failure: Throwable): Boolean = failure match {
    case e: HttpStatusException => HttpStatusException.isDurable(e.code)
    case _: PageNotStored       => true
    case _                      => false
  }
}
