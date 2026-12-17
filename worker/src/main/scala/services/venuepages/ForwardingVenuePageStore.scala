package services.venuepages

import services.cinemas.common.FilmDetail

/** `inner`, every call forwarded: a store that adds to some calls (the take history's [[services.tmdb.HistoryVenuePageStore]],
 *  a test store) overrides only those and keeps every other member of the contract. */
abstract class ForwardingVenuePageStore(inner: VenuePageStore) extends VenuePageStore {
  def get(key: VenuePageKey): Option[VenuePage]                 = inner.get(key)
  def put(page: VenuePage): Boolean                             = inner.put(page)
  def foreach(onPage: VenuePage => Unit): tools.ScanOutcome     = inner.foreach(onPage)
  def stored(key: VenuePageKey): StoredVenuePage                = inner.stored(key)
  def land(key: VenuePageKey, detail: FilmDetail): Boolean      = inner.land(key, detail)
}
