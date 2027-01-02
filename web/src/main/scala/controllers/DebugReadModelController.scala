package controllers

import models.CardId

import play.api.Mode
import play.api.mvc.*

/** The dev-only `/debug/readmodel` pages: the read model (`web_movies` plus per-film
 *  `web_screenings` counts) of `?country=` (the serving country by default) — the
 *  projection's output, so a film in the corpus but missing here is a projection gap,
 *  not a scrape gap — and one film's screenings, fetched when its row is expanded. */
class DebugReadModelController(cc: ControllerComponents, environment: Mode,
                               // What `/debug/readmodel` lists, per country.
                               readModels: DebugReadModels,
                               // What "now" is for the mirror badge's age reading.
                               clock: java.time.Clock, urls: SiteUrls) extends AbstractController(cc) {

  private given SiteUrls = urls

  /** The dump. A row's screenings come from [[debugReadModelScreenings]] on expand:
   *  inlining every showtime of the US read model (~100k screening docs) OOM'd the dev server. */
  def debugReadModel(): Action[AnyContent] = Action { request =>
    DevMode.gate(environment) {
      val country   = readModels.resolve(request)
      val readModel = readModels(country)
      val dump      = readModel.dump()
      DebugReadModelController.dumpReply(dump, country, readModel.source) { read =>
        given c: models.City = models.Poznan   // only for the shared debug navbar's city link
        views.html.debugReadModel(read, country, readModel.source, sameOrigin = readModels.countries.sizeIs > 1,
          mirror = readModel.mirrorAge(clock.instant()))
      }
    }
  }

  /** ONE read-model film's screening docs, every field of every showtime. */
  def debugReadModelScreenings(id: String): Action[AnyContent] = Action { request =>
    DevMode.gate(environment) {
      DebugReadModelController.screeningsReply(id, readModels(readModels.resolve(request)).screeningsOf(CardId(id)))
    }
  }
}

/** What the `/debug/readmodel` pages answer for what was read: pure, so the controller only reads and dispatches. */
object DebugReadModelController {
  import play.api.mvc.Results.*

  /** The dump's `page`, or a 503 when the read model could not be read whole. */
  def dumpReply(dump: Option[ReadModelDump], country: models.Country, source: String)(page: ReadModelDump => play.twirl.api.Html): Result =
    // Not a smaller listing: that reads as films missing from the read model.
    dump.fold(ServiceUnavailable(s"could not read the ${country.code} read model whole ($source)"))(read => Ok(page(read)))

  /** One film's screenings page, or a 503 when they could not be read. */
  def screeningsReply(id: String, screenings: Option[Seq[models.CityScreening]]): Result =
    // Not an empty list: that reads as "this film has no screenings".
    screenings.fold[Result](ServiceUnavailable(s"could not read the screenings of $id"))(read =>
      Ok(views.html.debugReadModelScreenings(id, read)))
}
