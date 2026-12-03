package services.cinemas.uk

/** [[VistaParser]] over Odeon's `WSVistaWebClient` payloads. */
object OdeonParser extends VistaParser(VistaChain.Odeon)
