package services.cinemas.common

import java.util.Locale

/** The credit line a Wix Events film evening carries in its description, as a small house writes it:
 *  "Tragikomödie / FR / 2025 / 104 Min. / R.: Pascal Elbé" (genre, countries, an optional production year, the runtime,
 *  the director with or without its "R.:" / "Regie:" label). The runtime segment anchors the line: what precedes it is
 *  genre, countries and year, what follows it the director. Countries are ISO codes (alpha-2 or alpha-3), read as German names. */
final case class WixFilmLine(
  genres:         Seq[String],
  countries:      Seq[String],
  year:           Option[Int],
  runtimeMinutes: Option[Int],
  directors:      Seq[String]
)

object WixFilmLine {
  val Empty: WixFilmLine = WixFilmLine(Nil, Nil, None, None, Nil)

  private val Runtime = """(?i)(\d+)\s*min\.?""".r
  private val Year    = """(\d{4})""".r
  private val Credit  = """(?i)(?:R\.|Regie)\s*:?\s*(.+)""".r

  /** The first line of `description` that has a runtime segment, read; none when no line has one (a talk evening's blurb). */
  def parse(description: String): Option[WixFilmLine] =
    description.linesIterator.flatMap(fromLine).nextOption()

  private def fromLine(line: String): Option[WixFilmLine] = {
    val parts = line.split(" / ").map(_.trim).toList
    parts.indexWhere(Runtime.matches(_)) match {
      case -1 => None
      case at =>
        val (before, after) = (parts.take(at).filterNot(Year.matches(_)), parts.drop(at + 1))
        Some(WixFilmLine(
          genres         = before.headOption.map(_.trim).filter(_.nonEmpty).toSeq,
          countries      = before.lift(1).toSeq.flatMap(names),
          year           = parts.take(at).collectFirst { case Year(y) => y.nn.toInt }, // `.nn`: the bound group is mandatory
          runtimeMinutes = parts(at) match { case Runtime(m) => Some(m.nn.toInt).filter(_ > 0); case _ => None }, // `.nn`: the bound group is mandatory
          directors      = after.headOption.toSeq.flatMap(directors)))
    }
  }

  private def directors(text: String): Seq[String] = {
    val names = text match { case Credit(rest) => rest.nn; case other => other } // `.nn`: the bound group is mandatory
    names.split(",").map(_.trim).filter(_.nonEmpty).toSeq
  }

  private val GermanNameByCode: Map[String, String] =
    Locale.getISOCountries.toSeq.flatMap { iso =>
      val locale = Locale.of("", iso)
      val name   = locale.getDisplayCountry(Locale.GERMAN)
      Seq(iso -> name, locale.getISO3Country.toUpperCase(Locale.ROOT) -> name).filter(_._2.nonEmpty)
    }.toMap

  /** "DE, NOR, DK" as German names; a code the JDK does not know is dropped, never shown as a code. */
  private def names(codes: String): Seq[String] =
    codes.split(",").toSeq.flatMap(code => GermanNameByCode.get(code.trim.toUpperCase(Locale.ROOT))).distinct
}
