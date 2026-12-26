package services.sharecards

import models.{City, CitySlug, Country, HomeCard}

/** What a place's share card previews: one city, or the whole country -- the `/` landing's card, drawn from the films
 *  shown most widely across its cities. `heading` is the line under the wordmark. */
final case class CardPlace(slug: CitySlug, heading: String)

object CardPlace {
  def of(city: City): CardPlace         = CardPlace(city.slug, city.heading)
  def home(country: Country): CardPlace = CardPlace(HomeCard.Slug, HomeCard.heading(country))

  /** Every card the country's worker draws: its home card, then its cities'. */
  def all(country: Country): Seq[CardPlace] = home(country) +: country.cities.map(of)
}
