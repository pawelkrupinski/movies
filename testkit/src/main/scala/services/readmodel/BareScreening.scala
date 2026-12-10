package services.readmodel

import models.{CardId, CityScreening, CitySlug, ScreeningId}

/** A film's row at one cinema with no showtimes and no page: for what reads only its ids, city and cinema. */
object BareScreening {
  def of(id: String, film: String, cinema: String, city: String = "poznan"): CityScreening =
    CityScreening(_id = ScreeningId(id), filmId = CardId(film), city = CitySlug(city), cinema = cinema, filmUrl = None, showtimes = Nil)
}
