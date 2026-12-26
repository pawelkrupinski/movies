package models

/** The share card of a country's `/` landing: drawn by the worker beside the cities' cards, as the place `home`, and
 *  redrawn every two weeks (`services.sharecards.CityCardService`). */
object HomeCard {
  /** The slug it is drawn under: no city may take it (`CountrySpec`). */
  val Slug: CitySlug = CitySlug("home")

  /** Its file name in a country's share-card directory. */
  val ShareImage: String = City.shareImageOf(Slug)

  /** The line under the wordmark, in the country's language: the `landing.title` message's suffix, here because the
   *  worker draws it. */
  def heading(country: Country): String = country.language.getLanguage match {
    case "pl" => "Repertuar kin w Twoim mieście"
    case "de" => "Kinoprogramm in deiner Stadt"
    case "es" => "Cartelera de cine en tu ciudad"
    case _    => "Cinema listings in your city"
  }
}
