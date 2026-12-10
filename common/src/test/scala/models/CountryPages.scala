package models

import org.scalatest.OptionValues

/** A country's pages and venues, each looked up by the name a reader knows it by. */
trait CountryPages { self: OptionValues =>
  protected def country: Country

  protected def page(slug: String): City = country.bySlug.get(CitySlug(slug)).value
  protected def venue(name: String): Cinema = Cinema.byDisplayName.get(name).value

  /** The slug of the page `name`'s venue is listed on. */
  protected def pageOf(name: String): String = City.forCinema(venue(name)).value.slug.value
}
