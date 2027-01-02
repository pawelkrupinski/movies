package testsupport

/** The URLs of an application mounted at the root, as Poland's is: what a spec rendering a view or building a controller
 *  by hand takes: a view has them as its implicit (`import testsupport.RootUrls.given`), a class as its `urls` argument
 *  (`RootUrls.siteUrls`). */
object RootUrls {
  given siteUrls: controllers.SiteUrls = new controllers.SiteUrls("/")
}
