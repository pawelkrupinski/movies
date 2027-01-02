package testsupport

/** The URLs of an application mounted at the root, as Poland's is: what a spec rendering a view or building a controller
 *  by hand takes (`import testsupport.RootUrls.given`). */
object RootUrls {
  given siteUrls: controllers.SiteUrls = new controllers.SiteUrls("/")
}
