package services.scrapes

import play.api.libs.json.*

/** The shapes of the two checked-in lists a venue's own-site check reads: `closure-notices.json` and `venue-websites.json`. */
object OwnSiteWire {

  /** A website entry: its URL, or none when the entry is no string (the file's `_` notes among them). */
  final case class Website(url: Option[String])

  /** `closure-notices.json` decodes straight into the domain value: the phrases that announce a closure, and the markers of a parked domain. */
  given Reads[OwnSiteEvidence.Notices] = Json.reads[OwnSiteEvidence.Notices]

  given Reads[Website] =
    Reads.StringReads.map(url => Website(Some(url))).orElse(Reads.pure(Website(None)))
}
