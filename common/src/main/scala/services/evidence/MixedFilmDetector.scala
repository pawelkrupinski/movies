package services.evidence

import models.{EmbeddedYear, SourceData}
import services.titles.SamePerson
import services.titles.TitleNormalizer

/**
 * Whether a venue's listing denies a film ([[deniesFilm]]), and whether two published director
 * credits name one person ([[creditSamePerson]]).
 *
 * The evidence is always what the CINEMAS published — never anything derived from
 * the resolution, which would just be the answer this is checking.
 */
object MixedFilmDetector {

  /** Does a venue's OWN published slot deny the film TMDB named (`film`, a `Tmdb` slot)?
   *  Its year — its own, else the one its title brackets — beyond
   *  `YearWindow.SlotYearImplausibility` of the film's, AND a director the film does not
   *  credit. Either alone is ordinary (a cinema prints its screening year, or credits a
   *  co-director); both together are a different film — the Met's 2026 "Samson i Dalila"
   *  broadcast (Darko Tresnjak) is not DeMille's 1949 picture. Directors are compared only
   *  when both sides spell one in Latin script: TMDB credits "王家衛" where a Polish cinema
   *  prints "Wong Kar Wai", and nothing here can tell those are one man. */
  def deniesFilm(slot: SourceData, film: SourceData, normalizer: TitleNormalizer)(using LatestTitleYear): Boolean = {
    val slotYear = slot.releaseYear.orElse(EmbeddedYear.ofAll(slot.rawTitle ++ slot.title, LatestTitleYear.current))
    slotYear.isDefined && latin(slot.director) && latin(film.director) &&
      services.titles.YearWindow.contradicts(slotYear, film.releaseYear, services.titles.YearWindow.SlotYearImplausibility) &&
      !creditSamePerson(slot.director, film.director, normalizer)
  }

  /** Does one of `names` spell in Latin script? Only then can it be compared with another name:
   *  TMDB credits "王家衛" where a Polish cinema prints "Wong Kar Wai". */
  private def latin(names: Seq[String]): Boolean =
    names.exists(tools.LatinScript.hasLetter)

  /** Do both sides credit the same person, on their raw published names? */
  def creditSamePerson(a: Iterable[String], b: Iterable[String], normalizer: TitleNormalizer): Boolean = {
    val credited = directorKeys(a, normalizer)
    directorKeys(b, normalizer).exists(credited)
  }

  /** Published director names as comparable keys.
   *
   *  Order-insensitive — a Japanese name is printed "Makoto Shinkai" by one cinema
   *  and "Shinkai Makoto" by the next — and whole-name, not per-word: two directors
   *  routinely share a given name ("Michael Bay", "Michael Mann"), so matching name
   *  by word would read them as one person. Comma-separated
   *  because some listings pack a whole crew into one string, exactly as the
   *  director walk's `split(",")` does. */
  private def directorKeys(names: Iterable[String], normalizer: TitleNormalizer): Set[String] =
    names.iterator.flatMap(_.split(",")).map(nameKey(_, normalizer)).filter(_.nonEmpty).toSet

  /** The fold reads letters NFD leaves alone the way [[SamePerson]] does: `sanitize` deletes
   *  them, and "Ozan Açıktan" keyed as "acktan" denied the "Ozan Aciktan" a German venue prints
   *  (Verify scrape recording #31). A long ō romanised "oh" reads as "o" ([[SamePerson.foldLongVowel]]). */
  private def nameKey(name: String, normalizer: TitleNormalizer): String =
    SamePerson.foldUndecomposed(name).split("[^\\p{L}\\p{N}]+").map(normalizer.sanitize).filter(_.nonEmpty)
      .map(SamePerson.foldLongVowel).sorted.mkString(" ")
}
