package services.cinemas.uk

import scala.jdk.CollectionConverters.*
import scala.util.Try

import org.jsoup.Jsoup
import play.api.libs.json.Json
import JacroAnswerWire.given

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
 * The site has no coming-soon page: a film with nothing on sale is not in the answer. Baker Street Abergavenny and the Coliseum
 * Brecon's plugin answers that request with a PHP critical error (HTTP 500, 2026-12-05); their home page lists the films now
 * showing, and each film's page every screening, so a failed answer falls back to the home page's film links.
 */
object JacroSiteParser {

  private val AjaxUrl = """"ajax_url":"([^"]+)"""".r

  /** The plugin's `admin-ajax.php` URL, from the home page. */
  def ajaxUrl(home: String): String =
    AjaxUrl.findFirstMatchIn(home).map(_.group(1).nn.replace("\\/", "/")) // `.nn`: the group is mandatory
      .getOrElse(throw new IllegalStateException("no 'ajax_url' on the Jacro home page — the plugin changed"))

  /** The film pages the full schedule links, once each, as the site serves them (`https`); the home page's own links when the plugin's answer failed. */
  def filmUrls(answer: Try[String], home: String): Seq[String] = answer.map(filmUrls).getOrElse(links(home, "the Jacro home page"))

  private def filmUrls(answer: String): Seq[String] = {
    val html = Json.parse(answer).as[JacroAnswerWire.Answer].html.getOrElse(throw new IllegalStateException("no 'html' in the Jacro full-schedule answer — the plugin changed"))
    links(html, "the Jacro full-schedule answer")
  }

  /** The film links of `html`; none when the plugin says it has no film (`<p>No Films Available.</p>` where the cards stand). */
  private def links(html: String, where: String): Seq[String] = {
    val page  = Jsoup.parse(html)
    val found = page.select("a[href*=/film/]").asScala.map(_.attr("href").trim.replaceFirst("^http://", "https://")).filter(_.nonEmpty).toSeq.distinct
    require(found.nonEmpty || page.select(".main-film-area").text.contains("No Films Available"), s"no film link in $where — the plugin changed")
    found
  }
}
