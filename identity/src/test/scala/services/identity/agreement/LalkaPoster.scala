package services.identity.agreement

import services.identity.FilmTable
import services.identity.vocabulary.PosterHash
import services.movies.SingleCountryNormalizer

/** TMDB's two "Lalka"s, and a venue's poster of the 2026 one. */
trait LalkaPoster {
  protected val venuePoster: String = "https://kino.example/lalka.jpg"
  protected val shown: PosterHash   = PosterHash(0x5a5a5a5a5a5aL)

  /** A hash `bits` away from the venue's poster. */
  protected def near(bits: Int): PosterHash = PosterHash(shown.bits ^ ((1L << bits) - 1))

  protected val lalkas: FilmTable = new FilmTable(Seq(FilmTable.F(1001, "Lalka", 2026, "Maciej Kawalski", 120),
    FilmTable.F(1002, "Lalka", 1968, "Wojciech Has", 159)), SingleCountryNormalizer.titleNormalizer)

  /** The venue's poster hashed, film 1001's a near match beside `others` of its own and film 1002's nothing like it. */
  protected def postersNaming1001(others: PosterHash*): HeldPosters =
    new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> (others :+ near(3)), 1002 -> Seq(PosterHash(-1L))))
}
