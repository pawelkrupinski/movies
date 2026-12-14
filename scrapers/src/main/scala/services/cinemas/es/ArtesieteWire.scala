package services.cinemas.es

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.lenientSeq
import services.cinemas.es.SpanishFeedText.text

/** The wire shape of Artesiete's `:fullsessionsinfo` prop: one object per session, the film's sheet repeated on it. Every
 *  field is text (the feed sends some numbers unquoted: [[SpanishFeedText.text]]), absent when missing; the mapping to
 *  domain values is [[ArtesieteParser]]'s. */
object ArtesieteWire {

  final case class Session(visibleEnWeb: Option[String], idEspectaculo: Option[String], titulo: Option[String], nombreEspectaculo: Option[String],
                           duracion: Option[String], nombreGenero: Option[String], tituloOriginal: Option[String], fechaEstreno: Option[String],
                           cartel: Option[String], sinopsis: Option[String], interpretes: Option[String], video: Option[String],
                           nombreCalificacion: Option[String], horaReal: Option[String], idCentro: Option[String], idPase: Option[String],
                           ventaRemota: Option[String], nombreSala: Option[String], nombreFormato: Option[String])

  private given Reads[Session] = (
    text("VisibleEnWeb") and text("ID_Espectaculo") and text("Titulo") and text("NombreEspectaculo") and text("Duracion") and text("NombreGenero") and
      text("TituloOriginal") and text("FechaEstreno") and text("Cartel") and text("Sinopsis") and text("Interpretes") and text("Video") and
      text("NombreCalificacion") and text("HoraReal") and text("ID_Centro") and text("ID_Pase") and text("VentaRemota") and text("NombreSala") and
      text("NombreFormato")
  )(Session.apply)

  /** The prop's array of sessions; a body that is no array fails. */
  val sessionsReads: Reads[Seq[Session]] = lenientSeq[Session]
}
