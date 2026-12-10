package integration

import services.agreementasks.FamilySource

import services.identity.vocabulary.VoterFamily
import tools.HttpFetch

/** The film-database families the agreement stage asks when a capture, a fill or the resolver-only dump answers its
 *  questions — over `fetch` (the signal-combination experiment's answer cache, else live), `families` only. Filmweb's
 *  programmes are named by today's date in Poland, which only the real clock names (the answer stores keep their pinned
 *  one). */
object LiveFamilySources {
  def of(fetch: HttpFetch, country: models.Country, families: Seq[VoterFamily]): Map[VoterFamily, FamilySource] =
    scripts.IdentitySlice.familySources(fetch, country, families, new models.VenueClock(java.time.Clock.systemUTC()))
}
