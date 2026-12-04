package services.cinemas.uk

/** Text as a UK venue's page shows it: a non-breaking space (jsoup keeps `&nbsp;` as one) is a space, a run of them one. */
private[uk] object UkText {
  extension (text: String)
    def plain: String = text.replaceAll("""[\s ]+""", " ").trim
}
