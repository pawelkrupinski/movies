package services.cinemas.es

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{allOrEmpty, lenient, lenientSeq, lenientSeqOrEmpty}
import services.cinemas.es.SpanishFeedText.text

/** The wire shapes of an Ocine venue's ticketing API: the cartelera and a film's detail. Every field is absent when
 *  missing or mistyped; the mapping to domain values is [[OcineParser]]'s. */
object OcineWire {

  /** The cartelera: the running programme (`pelicules`, required: a body without it is no cartelera), the upcoming releases and the advance sales. */
  final case class Cartelera(pelicules: Seq[FilmRef], estrenes: Seq[FilmRef], anticipades: Seq[FilmRef])

  final case class FilmRef(id: Option[Long])

  /** A film's detail object: its own sheet, its own showing (it acts as the first variant) and its `subPelicules` variants. */
  final case class Film(id: Option[Long], titol: Option[String], durada: Option[String], genereComercial: Option[String], titolOriginal: Option[String],
                        dataEstrena: Option[String], sinopsis: Option[String], actor1: Option[String], actor2: Option[String], actriu1: Option[String],
                        actriu2: Option[String], director: Option[String], videoExtern: Option[String], classificacio: Option[String],
                        own: Variant, variants: Seq[Variant])

  /** One way of showing a film: its format descriptions and its sessions. */
  final case class Variant(propietatsDesc: Seq[String], sessions: Seq[Session])

  /** `data` and `hora` are the venue's own wall clock, as sent (untrimmed). */
  final case class Session(data: Option[String], hora: Option[String], planificacio: Option[Long], nomSala: Option[String])

  private given Reads[FilmRef] = lenient[Long]("id").map(FilmRef(_))

  private given Reads[Session] = (lenient[String]("data") and lenient[String]("hora") and lenient[Long]("planificacio") and text("nomSala"))(Session.apply)

  private given Reads[Variant] = (allOrEmpty[String]("propietatsDesc") and lenientSeqOrEmpty[Session]("sessions"))(Variant.apply)

  given Reads[Cartelera] = (
    (__ \ "pelicules").read(using lenientSeq[FilmRef]) and lenientSeqOrEmpty[FilmRef]("estrenes") and lenientSeqOrEmpty[FilmRef]("anticipades")
  )(Cartelera.apply)

  given Reads[Film] = (
    lenient[Long]("id") and text("titol") and text("durada") and text("genereComercial") and text("titolOriginal") and text("dataEstrena") and
      text("sinopsis") and text("actor1") and text("actor2") and text("actriu1") and text("actriu2") and text("director") and text("videoExtern") and
      text("classificacio") and summon[Reads[Variant]] and lenientSeqOrEmpty[Variant]("subPelicules")
  )(Film.apply)
}
