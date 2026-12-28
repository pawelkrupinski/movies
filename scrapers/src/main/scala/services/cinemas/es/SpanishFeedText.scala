package services.cinemas.es

import java.util.Locale

import play.api.libs.json.{__, Reads}
import tools.TextNormalization

/** How the Spanish box-office feeds (taquilla.com's JSON, Artesiete's session
 *  props, Ocine's ticketing API) spell a field and a certificate, read the one way every Spanish own-source
 *  parser shares. */
private[es] object SpanishFeedText {

  /** Lower-cased, accents off: "Catalán" and "CATALÁN", "AÑOS" and "años" read alike. */
  def fold(s: String): String = TextNormalization.deburr(s.toLowerCase(Locale.ROOT))

  /** The field `key` as text, trimmed -- a number the feed sends unquoted read as its digits; none when it is absent,
   *  blank, or a placeholder with no letter or digit in it ("-" for no cast or trailer, Artesiete Fan's ballet
   *  relay, 2026-12-05). */
  def text(key: String): Reads[Option[String]] =
    (__ \ key).readNullable(using fieldText).map(_.flatten).orElse(Reads.pure(None))

  private val fieldText: Reads[Option[String]] =
    Reads.StringReads.map(_.trim).orElse(Reads.JsNumberReads.map(_.value.toString)).map(Some(_).filter(_.exists(_.isLetterOrDigit)))

  /** The certificate the way SensaCine prints it: "+12" for "M-12", "+16" and "NO
   *  RECOMENDADA PARA MENORES DE 16 AÑOS", "+7" for "Mayores de 7 años" and Catalan "7 anys"; "APTA" for
   *  "TP" and "APTA PARA TODOS LOS PÚBLICOS"; none while it is pending ("PDC",
   *  "Pendiente de Calificacion") or a placeholder ("-"). Anything else upper-cased. */
  def certificate(raw: String): Option[String] = {
    val folded = fold(raw.trim)
    if folded == "pdc" || folded.contains("pendiente") || !folded.exists(_.isLetterOrDigit) then None
    else if folded == "tp" || folded.contains("todos los publicos") then Some("APTA")
    else Years.findFirstMatchIn(folded).map(m => s"+${Option(m.group(1)).getOrElse(m.group(2))}")
      .orElse(Some(raw.trim.toUpperCase(Locale.ROOT)))
  }
  private val Years = """(?:^m-|^\+|menores de |^(?=\d{1,2}$))(\d{1,2})|(\d{1,2})\s*an[oy]s""".r
}
