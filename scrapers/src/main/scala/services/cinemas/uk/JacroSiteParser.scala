package services.cinemas.uk

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import play.api.libs.json.Json

/**
 * Pure reader of a cinema's own Jacro-plugin site (East Coast Cinema Lowestoft, Strand Belfast, The Avenue Minehead:
 * WordPress with the Jacro cinema plugin on Tapos ticketing, a site of its own, not Reel's or WTW's), captured 2026-12-05:
 *
 *  - the home page carries the venue's cinema id (`<input name="cinema_id">`) and the plugin's `"ajax_url"` (The Avenue is
 *    one site of a multisite, `sandbcinemas.co.uk/minehead/`, whose `admin-ajax.php` sits at the host's root);
 *  - the plugin's `jacro_filter_result` answer ([[WtwCinemasClient.fullSchedule]]) is `{"html": …}`, a card per film with
 *    screenings on sale, each linking the film's own page (`/<venue>/film/<id>/<slug>`, printed `http://`);
 *  - each film page holds every screening and the film's facts ([[JacroFilmPage]]).
 *
 * The site has no coming-soon page: a film with nothing on sale is not in the answer.
 */
object JacroSiteParser {

  private val AjaxUrl = """"ajax_url":"([^"]+)"""".r

  /** The plugin's `admin-ajax.php` URL, from the home page. */
  def ajaxUrl(home: String): String =
    AjaxUrl.findFirstMatchIn(home).map(_.group(1).replace("\\/", "/"))
      .getOrElse(throw new IllegalStateException("no 'ajax_url' on the Jacro home page — the plugin changed"))

  /** The film pages the full schedule links, once each, as the site serves them (`https`). */
  def filmUrls(answer: String): Seq[String] = {
    val html  = (Json.parse(answer) \ "html").asOpt[String].getOrElse(throw new IllegalStateException("no 'html' in the Jacro full-schedule answer — the plugin changed"))
    val links = Jsoup.parse(html).select("a[href*=/film/]").asScala.map(_.attr("href").trim.replaceFirst("^http://", "https://")).filter(_.nonEmpty).toSeq.distinct
    require(links.nonEmpty, "no film link in the Jacro full-schedule answer — the plugin changed")
    links
  }
}
