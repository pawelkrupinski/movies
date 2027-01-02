package modules.webwiring

import controllers.{BrowsePage, CityRequests, FilmCardFragments, ListingHtml, ListingRenders, ListingResponse,
  MovieController, MovieControllerService, PageTags}
import play.api.Mode
import play.api.mvc.ControllerComponents

/** The city listing's controller and its pieces — the listing's HTML, how it is served, the browse pages — wired over
 *  one deployment's [[CityRequests]] and schedules: the composition root's (`CityPagesWiring`) and the controller
 *  specs' one assembly. */
object MovieControllerWiring {
  def movieController(cc: ControllerComponents, cityRequests: CityRequests, movieControllerService: MovieControllerService,
                      oauthProviders: Set[String], environment: Mode, minifier: tools.Minifier, pageTags: () => PageTags,
                      filmCards: FilmCardFragments, recordRender: (String, Long) => Unit,
                      siteUrls: controllers.SiteUrls): MovieController = {
    val html = new ListingHtml(oauthProviders, environment, minifier, pageTags, filmCards, urls = siteUrls)
    new MovieController(cc, cityRequests,
      new ListingResponse(cityRequests, movieControllerService, html, new ListingRenders(recordRender)),
      new BrowsePage(cityRequests, movieControllerService, oauthProviders, minifier, pageTags, filmCards, urls = siteUrls))
  }
}
