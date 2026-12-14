package controllers

import scala.io.Source
import scala.util.Using

import models.InstalledBuildSlugs
import play.api.libs.functional.syntax.*
import play.api.libs.json.{JsArray, JsObject, JsTrue, Json, Reads, __}
import play.api.mvc.*
import tools.WireReads

/**
 * Serves the mobile app-association files that let `https://kinowo.net/...`
 * URLs open the native apps directly (iOS Universal Links, Android App Links)
 * instead of the website. The same links — including the copy-to-clipboard
 * filter links — therefore deep-link into the app when it is installed and fall
 * back to the browser when it is not.
 *
 *  - `/.well-known/apple-app-site-association` — iOS. MUST be served as
 *    `application/json` with NO file extension (Apple's CDN fetches this exact
 *    path); the bytes live in `resources/wellknown/apple-app-site-association`.
 *  - `/.well-known/assetlinks.json` — Android Digital Asset Links.
 *
 * The bodies are checked-in resources rather than rendered here so editing a
 * fingerprint or app-ID is a one-file change with no Scala recompile of logic —
 * with one generated addition to the AASA, [[WellKnownController.withInstalledBuildExcludes]].
 */
class WellKnownController(cc: ControllerComponents) extends AbstractController(cc) {

  private def resource(path: String): String =
    Using.resource(Option(getClass.getResourceAsStream(path))
      .getOrElse(throw new IllegalStateException(s"missing classpath resource $path")))(
      stream => Source.fromInputStream(stream, "UTF-8").mkString)

  // Loaded once at construction so a missing/renamed resource fails fast at
  // boot rather than 500-ing the first app that probes the association file.
  private val appleAppSiteAssociationBody =
    WellKnownController.withInstalledBuildExcludes(resource("/wellknown/apple-app-site-association"))
  private val assetLinksBody              = resource("/wellknown/assetlinks.json")

  def appleAppSiteAssociation: Action[AnyContent] = Action {
    Ok(appleAppSiteAssociationBody).as(JSON)
  }

  def assetLinks: Action[AnyContent] = Action {
    Ok(assetLinksBody).as(JSON)
  }
}

object WellKnownController {

  /**
   * TEMPORARY, with [[models.LegacySlugOwners]]: `aasa` with an exclude for every
   * city link installed iOS builds from before slugs were per country
   * (`mobile-ios-2.0.11`) open on the wrong city ([[InstalledBuildSlugs.misopened]])
   * — its listing and everything under it. Such a build drops a link's country
   * segment and picks the city by slug, so `/uk/york/` would open Pennsylvania's
   * York and `/uk/rochester/` (a UK town on Chatham's page) Rochester, New York;
   * excluded, the link opens in Safari on the right page. Inserted after the file's own excludes,
   * ahead of the claims they carve out of: iOS takes the first component that
   * matches.
   */
  def withInstalledBuildExcludes(aasa: String): String = {
    val file = Json.parse(aasa).as[Aasa]
    val (first, rest) = file.applinks.details match {
      case head +: tail => (head, tail)
      case _            => throw new IllegalArgumentException("apple-app-site-association has no applinks.details")
    }
    val (excludes, claims) = first.components.span(_.isExclude)
    val added = InstalledBuildSlugs.misopened.flatMap { case (country, segment) =>
      Seq(s"${country.pathPrefix}/$segment/", s"${country.pathPrefix}/$segment/*")
        .map(path => Json.obj("/" -> path, "exclude" -> JsTrue))
    }
    val detail   = first.body + ("components" -> JsArray(excludes.map(_.body) ++ added ++ claims.map(_.body)))
    val applinks = file.applinks.body + ("details" -> JsArray(detail +: rest.map(_.body)))
    Json.prettyPrint(file.body + ("applinks" -> applinks))
  }

  /** One `components` entry of an applinks detail: whether it is an exclude, and the entry itself, kept whole. */
  private final case class Component(isExclude: Boolean, body: JsObject)
  /** An applinks detail: its components, and the detail itself, kept whole. */
  private final case class Detail(components: Seq[Component], body: JsObject)
  /** The file's `applinks`: its details, and the object itself, kept whole. */
  private final case class Applinks(details: Seq[Detail], body: JsObject)
  /** The apple-app-site-association file: its `applinks`, and the document itself, kept whole (the rest of it is served as it stands). */
  private final case class Aasa(applinks: Applinks, body: JsObject)

  private given Reads[Component] = (WireReads.lenient[Boolean]("exclude").map(_.contains(true)) and Reads.JsObjectReads)(Component.apply)
  private given Reads[Detail]    = ((__ \ "components").read[Seq[Component]] and Reads.JsObjectReads)(Detail.apply)
  private given Reads[Applinks]  = ((__ \ "details").read[Seq[Detail]] and Reads.JsObjectReads)(Applinks.apply)
  private given Reads[Aasa]      = ((__ \ "applinks").read[Applinks] and Reads.JsObjectReads)(Aasa.apply)
}
