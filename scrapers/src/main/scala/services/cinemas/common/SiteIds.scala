package services.cinemas.common

/** A film's id on the one site a scraper reads (CLAUDE.md, "Typed ids, not strings"): names nothing on any other site. */
opaque type SiteFilmId = String

object SiteFilmId {
  def apply(value: String): SiteFilmId = value
  extension (id: SiteFilmId) def value: String = id
  given CanEqual[SiteFilmId, SiteFilmId] = CanEqual.derived
  given Ordering[SiteFilmId] = Ordering.String
}

/** An event's -- a screening's or a programme entry's -- id on the one site a scraper reads. */
opaque type SiteEventId = String

object SiteEventId {
  def apply(value: String): SiteEventId = value
  extension (id: SiteEventId) def value: String = id
  given CanEqual[SiteEventId, SiteEventId] = CanEqual.derived
}

/** A showtime's id on the one site a scraper reads: what its booking link names. */
opaque type SiteScreeningId = String

object SiteScreeningId {
  def apply(value: String): SiteScreeningId = value
  extension (id: SiteScreeningId) def value: String = id
  given CanEqual[SiteScreeningId, SiteScreeningId] = CanEqual.derived
}

/** A screen's id in a venue, on the one site a scraper reads. */
opaque type SiteScreenId = String

object SiteScreenId {
  def apply(value: String): SiteScreenId = value
  extension (id: SiteScreenId) def value: String = id
  given CanEqual[SiteScreenId, SiteScreenId] = CanEqual.derived
}

/** A YouTube video's id, as a site's film record names its trailer. */
opaque type YoutubeVideoId = String

object YoutubeVideoId {
  def apply(value: String): YoutubeVideoId = value
  extension (id: YoutubeVideoId) def value: String = id
  given CanEqual[YoutubeVideoId, YoutubeVideoId] = CanEqual.derived
}

/** A TMDB film id as a site states it, kept as the text sent (a site's own data, so not yet a checked `models.TmdbId`: leading zeros and overflow are its to answer for). */
opaque type SiteTmdbId = String

object SiteTmdbId {
  def apply(value: String): SiteTmdbId = value
  extension (id: SiteTmdbId) def value: String = id
  given CanEqual[SiteTmdbId, SiteTmdbId] = CanEqual.derived
}
