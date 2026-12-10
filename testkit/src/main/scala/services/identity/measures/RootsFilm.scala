package services.identity.measures

import services.identity.vocabulary.FilmCast

/** "Roots" (1954): a TMDB film with every fact a record can hold, so a format that drops one shows. */
object RootsFilm {
  val record: Film = Film("Roots", Some("Raíces"), Seq("Raices", "Wurzeln"), Some(1954), Some(83), Some(Seq("Benito Alazraki")),
    Some(Seq("MX")), Some(1.5), 47395, Some(java.time.LocalDate.of(1955, 4, 21)), Some("MXUS"), Seq(85, 80), Some("MX1955P"), 123,
    Some("US=PG"), Some("es"), 18, FilmCast.ofPairs(Seq(Seq(1, 2), Seq(3))))
}
