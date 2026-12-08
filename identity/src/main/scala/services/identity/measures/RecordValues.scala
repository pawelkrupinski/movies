package services.identity.measures

import java.util.Locale

/** The small values every film record repeats -- a year, a runtime, a country code, a language code -- each held as ONE
 *  shared instance, which a record's decoders ([[services.identity.IdentityAnswerBson]], [[TmdbFilmRecord]]) hand out in
 *  place of the equal one they decoded: a `Some` per year, runtime and language and a `String` per country code were held
 *  by each of a corpus's ~35k records (docs/design/identity-model-memory.md, stage 4). Immutable tables, built once. */
object RecordValues {
  /** The numbers shared: every year and runtime a record states lies below. */
  private val Numbers: Int = 2200
  private val numbers: IndexedSeq[Option[Int]] = IndexedSeq.tabulate(Numbers)(Some(_))
  private val countries: Map[String, String] = Locale.getISOCountries.map(code => code -> code).toMap
  private val soleCountries: Map[String, Option[Seq[String]]] = countries.map { case (code, shared) => code -> Some(List(shared)) }
  private val languages: Map[String, Option[String]] = Locale.getISOLanguages.map(code => code -> Some(code)).toMap

  /** `value` as the shared instance of its number ([[Numbers]] and above as it is). */
  def number(value: Option[Int]): Option[Int] = value match {
    case Some(n) if n >= 0 && n < Numbers => numbers(n)
    case other                            => other
  }

  /** `codes` (ISO-3166-1) as shared instances: one known code's whole list, else each known code's string. */
  def countriesOf(codes: Seq[String]): Option[Seq[String]] = codes match {
    case Seq(code) => soleCountries.getOrElse(code, Some(codes))
    case _         => Some(codes.map(code => countries.getOrElse(code, code)))
  }

  /** `code` (ISO 639-1) as its shared instance; a code the JDK does not list, interned. */
  def language(code: String): Option[String] = languages.getOrElse(code, Some(code.intern))
}
