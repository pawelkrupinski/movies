package controllers

import models.*
import play.api.Mode
import play.api.mvc.*

/** The dev-only rating cadence page (`/debug/cadence`) of the country `debugCountries` selects. */
class CadenceController(cc: ControllerComponents, debugCountries: DebugCountries, environment: Mode,
                        // What "now" is for the page's own age readings (the mirror badge, the cadence).
                        clock: java.time.Clock, urls: SiteUrls) extends AbstractController(cc) {

  private given SiteUrls = urls

  /** Dev-only: the per-(rating source, film) adaptive refresh cadence. Films are
   *  grouped by their current refresh interval, slowest (most backed-off / stable)
   *  first, with the last two displayed-value changes shown on hover. Reads the
   *  worker-written `rating_cadence` collection + names the films from the same
   *  corpus-listing snapshot `/debug` renders. */
  def cadence(): Action[AnyContent] = Action.async { request =>
    DevMode.gateAsync(environment) {
      val country = debugCountries.resolve(request)
      given ec: scala.concurrent.ExecutionContext = cc.executionContext
      val now = clock.instant()
      CadenceSnapshots.report(debugCountries.stackFor(country), now).map { case (report, mirror) =>
        given c: City = models.Poznan   // only for the shared debug navbar's city link
        Ok(views.html.cadence(report, now, current = country, sameOrigin = debugCountries.switchable, mirror = mirror))
          .withCookies(debugCountries.selectionCookie(request).toSeq*)
      }
    }
  }
}
