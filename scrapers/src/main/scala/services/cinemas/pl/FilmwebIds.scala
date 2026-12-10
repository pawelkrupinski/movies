package services.cinemas.pl

import play.api.libs.json.Reads

/** A cinema's id at Filmweb. */
opaque type FilmwebCinemaId = Int

object FilmwebCinemaId {
  def apply(value: Int): FilmwebCinemaId = value
  extension (id: FilmwebCinemaId) def value: Int = id
  given CanEqual[FilmwebCinemaId, FilmwebCinemaId] = CanEqual.derived
  given Reads[FilmwebCinemaId] = Reads.of[Int]
}

/** A town's id at Filmweb. */
opaque type FilmwebTownId = Int

object FilmwebTownId {
  def apply(value: Int): FilmwebTownId = value
  extension (id: FilmwebTownId) def value: Int = id
  given CanEqual[FilmwebTownId, FilmwebTownId] = CanEqual.derived
  given Reads[FilmwebTownId] = Reads.of[Int]
}
