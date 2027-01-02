package controllers

import models.{Country, HomeCard, ResolvedMovie}
import play.api.mvc.RequestHeader

/** One card on the dev-only share-card gallery: its caption, where production serves it (`None`: the film has no
 *  card yet), and where this dev server shows it (`None`: its file is not on this machine — "not drawn yet"). */
final case class GalleryCard(label: String, productionUrl: Option[String], localUrl: Option[String])

/** What the two gallery pages ([[ShareCardGalleryController]]) show: every city card of a country plus its home
 *  card, and a sample of the films it is showing — each at its production address ([[ShareCardUrl]]) and, when the
 *  file is on disk ([[ShareCardFiles]]), at the dev route that serves it. */
object ShareCardGallery {
  val DefaultCountry: Country = Country.Poland
  val DefaultFilmLimit: Int   = 30

  /** `?country=`, else Poland. */
  def countryOf(request: RequestHeader): Country =
    request.getQueryString("country").flatMap(Country.byCode).getOrElse(DefaultCountry)

  /** The country's landing card. */
  private def homeCard(country: Country, files: ShareCardFiles, urls: SiteUrls): GalleryCard =
    GalleryCard("home", Some(ShareCardUrl.home(country)), local(country, HomeCard.ShareImage, files, urls))

  /** Every city of the country's roster, in roster order. */
  private def cityCards(country: Country, files: ShareCardFiles, urls: SiteUrls): Seq[GalleryCard] =
    country.cities.map(city => GalleryCard(city.labels.nominative, Some(ShareCardUrl.city(city)),
      local(country, city.shareImage, files, urls)))

  /** The home card, then every city card. */
  def cityPage(country: Country, files: ShareCardFiles, urls: SiteUrls): Seq[GalleryCard] = homeCard(country, files, urls) +: cityCards(country, files, urls)

  /** The cards of the first `limit` films ([[DefaultFilmLimit]] when absent or not positive) of `country`'s read
   *  model and how many films it shows, or why there is no such read model to read. */
  def filmPage(readModels: DebugReadModels, country: Country, limit: Option[Int], files: ShareCardFiles, urls: SiteUrls): Either[String, (Seq[GalleryCard], Int)] =
    readModels.moviesOf(country).map(films =>
      filmCards(films, country, limit.filter(_ > 0).getOrElse(DefaultFilmLimit), files, urls) -> films.size)

  /** The first `limit` films by title. */
  private def filmCards(films: Seq[ResolvedMovie], country: Country, limit: Int, files: ShareCardFiles, urls: SiteUrls): Seq[GalleryCard] =
    films.sortBy(_.title).take(limit).map(film => GalleryCard(film.title, ShareCardUrl.film(film, country),
      film.shareCard.map(ShareCardFiles.fileOf).flatMap(local(country, _, files, urls))))

  private def local(country: Country, file: String, files: ShareCardFiles, urls: SiteUrls): Option[String] =
    files.find(country, file).map(_ => urls.ShareCardGalleryController.file(country.code, file).url)
}
