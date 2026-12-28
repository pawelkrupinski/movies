package clients.tools

import java.util.IdentityHashMap
import scala.compiletime.asMatchable

import services.cinemas.common.{CinemaScraper, DetailEnricher}

/**
 * The scrapers a scraper is built from, read off its fields by reflection: what a test holds a wrapper's answers to
 * without trusting the wrapper to say what it wraps. Only scraper-typed fields (and collections of them) are followed;
 * a thunk (`SourceFallbackScraper`'s fallback, `RetiredSourceScraper`'s reason) is not run.
 */
object WrappedScrapers {

  /** `scraper` and every scraper inside it, outermost first, each once. */
  def within(scraper: CinemaScraper): Seq[CinemaScraper] = {
    val seen = new IdentityHashMap[AnyRef, Unit]()
    def walk(value: Any): List[CinemaScraper] = value.asMatchable match {
      case s: CinemaScraper if !seen.containsKey(s) =>
        seen.put(s, ())
        s :: fieldsOf(s).flatMap(walk)
      case values: Iterable[?] => values.toList.flatMap(walk)
      case _                   => Nil
    }
    walk(scraper)
  }

  /** The clients inside `scraper` that read its venue's own film pages. */
  def ownPageReaders(scraper: CinemaScraper): Seq[DetailEnricher] =
    within(scraper).collect { case reader: DetailEnricher if reader.cinema == scraper.cinema => reader }

  private def fieldsOf(value: AnyRef): List[Any] =
    Iterator.iterate[Class[?]](value.getClass)(_.getSuperclass).takeWhile(_ != null).toList
      .flatMap(_.getDeclaredFields.toList)
      .filterNot(f => java.lang.reflect.Modifier.isStatic(f.getModifiers))
      .flatMap(f => scala.util.Try { f.setAccessible(true); f.get(value) }.toOption)
}
