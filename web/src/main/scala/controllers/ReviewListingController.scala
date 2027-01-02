package controllers

import services.review.ReviewClusterId
import models.Country
import play.api.Mode
import play.api.mvc.*

/** One production listing explained (`/debug/review/listing`, [[services.review.ListingExplain]]): its take, where its take history is,
 *  the latest decision trace, its judgements and its cluster on the review pages -- the listings `venue` (every venue
 *  when left out) bills as `title` exactly, else those whose title contains it to pick from. Production 404s it. */
class ReviewListingController(cc: ControllerComponents, environment: Mode, reads: ReviewListingReads, labels: ReviewLabels,
                              // Why the page may be empty (no mirror, no labels file), for its banner.
                              notices: Seq[String], urls: SiteUrls) extends AbstractController(cc) {

  private given SiteUrls = urls

  def listing(country: String, venue: Option[String], title: String): Action[AnyContent] = Action {
    DevMode.gate(environment) {
      val wantedVenue = venue.map(_.trim).filter(_.nonEmpty)
      val found       = Country.byCode(country).flatMap(c => reads.listingsBilled(c, wantedVenue, title).map(c -> _))
      ReviewListingAnswer.billed(country, found).fold(identity, page(_, wantedVenue, title))
    }
  }

  private def page(billed: ReviewListingAnswer.Billed, wantedVenue: Option[String], title: String): Result = {
    val labelsRead = labels.read()
    val explains   = billed.keys.map(reads.explained(billed.country, _, labelsRead._1))
    val said       = ReviewListingAnswer.said(billed, title).toSeq ++ labelsRead._2 ++ notices
    Ok(views.html.reviewListing(ListingExplainView(billed.country, wantedVenue, title, explains, billed.near, said)))
      .withHeaders("Content-Security-Policy" -> controllers.CspFilter.WithGoogleFonts)
  }

  /** One review card's "Why" fold-out (`/debug/review/why`), read when it is opened: each member listing's trace --
   *  the evidence for and against the film it weighed, every rule's refusal, the candidates it scored and what it
   *  searched. */
  def why(country: String, cluster: String): Action[AnyContent] = Action {
    DevMode.gate(environment) {
      ReviewListingAnswer.why(country, cluster, Country.byCode(country).flatMap(reads.why(_, ReviewClusterId(cluster))))
    }
  }
}
