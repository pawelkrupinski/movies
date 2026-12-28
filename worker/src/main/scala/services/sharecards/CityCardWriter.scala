package services.sharecards

import java.nio.file.{Files, Path}
import java.time.Instant

import scala.util.Try

import play.api.Logging
import tools.{CityCardRenderer, Digest}

/** Draws a place's card (a city's, or the country's home card) from its current films ([[CityFilms]]) and writes it to the share-card directory — or, when it
 *  would be the picture already on disk, only marks it rendered now. When a city is due is [[CityCardService]]'s. */
final class CityCardWriter(store: ShareCardStore, films: CityFilms, brand: CityCardRenderer.Brand, metrics: ShareCardMetrics) extends Logging {
  import ShareCardMetrics.CityOutcome

  /** Draw and write `city`'s card, stamped `now` (the instant its unit of work began). A city with no card the directory has no room for is refused first, before its
   *  films are read or a poster decoded. */
  def render(city: CardPlace, now: Instant): String = {
    val (outcome, posters) = Try(draw(city, now)).recover { case e: Exception =>
      CityCardWriter.complaint(city, e).foreach(line => logger.warn(line))
      (CityCardWriter.failure(e), 0)
    }.fold(throw _, identity)
    logger.info(s"city card: ${city.slug} $outcome — $posters posters")
    metrics.cityRender(outcome)
    outcome
  }

  /** The card drawn and written — unless the one on disk is that picture already — and stamped `now`: what it came to
   *  and how many posters it holds. */
  private def draw(city: CardPlace, now: Instant): (String, Int) = {
    val path    = store.cityCardPath(city.slug)
    store.admitNew(path)
    val posters = films.of(city.slug, now).iterator.map(store.posterPath).filter(Files.isRegularFile(_)).take(CityCardRenderer.PosterCount).toVector
    val version = versionOf(city, posters)
    val outcome = CityCardWriter.outcome(store.version(path), version)
    if outcome == CityOutcome.Rendered then store.writeAtomically(path, CityCardDrawing.png(city.heading, brand, posters), version)
    // The schedule reads the injected clock, so the file is stamped by it, not the filesystem's.
    val _ = store.touch(path, now) // false: the file is gone, and the next run renders it
    (outcome, posters.size)
  }

  /** The card's version: everything it draws — the template, the heading, the brand and, of each
   *  poster, its film and the poster's own version. */
  private def versionOf(city: CardPlace, posters: Seq[Path]): String =
    // the brand as the stamp was always made of it (its case class rendering): a changed form would re-draw every card
    Digest.sha256Hex((Seq(CityCardWriter.TemplateVersion.toString, city.heading, s"Brand(${brand.name},${brand.host},${brand.filmweb})") ++
      posters.map(poster => s"${poster.getFileName}:${store.version(poster).getOrElse("")}")).mkString("\u0000")).take(16)
}

object CityCardWriter {
  /** What a draw comes to over the `stored` card's version: unchanged when it is the card's `version` already, else rendered. */
  private[sharecards] def outcome(stored: Option[String], version: String): String =
    if stored.contains(version) then ShareCardMetrics.CityOutcome.Unchanged else ShareCardMetrics.CityOutcome.Rendered

  /** What a draw that threw ends as: refused when the directory has no room for the card, else failed. */
  private[sharecards] def failure(e: Exception): String = e match {
    case _: NoRoomForShareCard => ShareCardMetrics.CityOutcome.Refused
    case _                     => ShareCardMetrics.CityOutcome.Failed
  }

  /** The warning a draw that threw is logged with: none for a refusal, which the room's own counter reports. */
  private[sharecards] def complaint(city: CardPlace, e: Exception): Option[String] =
    e match {
      case _: NoRoomForShareCard => None
      case _                     => Some(s"city card: ${city.slug} could not be drawn: ${e.getClass.getSimpleName}: ${e.getMessage}")
    }

  /** Bumped when the card's look changes, so every card re-renders at its next phase. */
  val TemplateVersion: Int = 1
}
