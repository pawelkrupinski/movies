// The films a visitor hid, as this device keeps them: one list per country, in localStorage.

/* global currentCountryCode */  // city.js
/* global decodeNames, forgetStored, forgetStoredWithPrefix, readStoredFlag, readStoredJson, storeJson */  // local-store.js
/* exported getHidden, hiddenFilmsUnion, legacyHiddenFilmsOwner, setHidden */

// Hidden films are kept PER COUNTRY (`hiddenFilms:<cc>`), as the server and
// the apps keep them: showtimes.cc serves /uk, /de, /us and /es from one
// origin, so one list there was every country's at once — a /uk hide was in
// the list the /de page filtered and counted by, and a sign-in on /de had to
// be told (by a marker saying which country the list mirrored) not to union
// /uk's titles into the /de account. A list's key names its country: this
// page's when none is named.
function _hiddenFilmsKey(country) { return 'hiddenFilms:' + (country || currentCountryCode()); }
function _storedHiddenFilms(country) { return readStoredJson(_hiddenFilmsKey(country), decodeNames) || []; }
// Both lists' titles, each once: what a union of two hidden lists keeps. A value that is no list (storage someone
// else wrote) adds nothing.
function hiddenFilmsUnion(a, b) {
  return [...new Set([...(Array.isArray(a) ? a : []), ...(Array.isArray(b) ? b : [])])];
}
// The single list (and its marker) earlier builds kept — and the legacy
// cookie `_migrate` (`local-store.js`) still lifts into — moved into the bucket of the
// country it belongs to: the one the marker names, else this page's. Lazy,
// on every read, so a list written under the old key at any point (a
// pre-upgrade tab, the cookie) lands in its bucket rather than being lost.
const LEGACY_HIDDEN_FILMS_KEY = 'hiddenFilms';
const LEGACY_HIDDEN_FILMS_COUNTRY_KEY = 'hiddenFilmsCountry';
// The country the legacy list belongs to: the one its marker names, when that is a country code, else this page's.
function legacyHiddenFilmsOwner(marker, pageCountry) {
  return marker && /^[a-z]{2}$/.test(marker) ? marker : pageCountry;
}
function _settleLegacyHiddenFilms() {
  const legacy = readStoredJson(LEGACY_HIDDEN_FILMS_KEY, decodeNames);
  if (legacy === null) return;
  const owner = legacyHiddenFilmsOwner(readStoredFlag(LEGACY_HIDDEN_FILMS_COUNTRY_KEY), currentCountryCode());
  storeJson(_hiddenFilmsKey(owner), hiddenFilmsUnion(_storedHiddenFilms(owner), legacy));
  forgetStored(LEGACY_HIDDEN_FILMS_KEY);
  forgetStored(LEGACY_HIDDEN_FILMS_COUNTRY_KEY);
  // Every country's cached validators described the one old list, and were
  // only replayed while it mirrored that country: after the move a bucket
  // can be empty that they vouch for. Forget them all, so each country's
  // next reconcile takes the server's list instead of a 304.
  forgetStoredWithPrefix('hiddenFilmsEtag:', 'hiddenFilmsLastModified:');
}
function getHidden(country) {
  _settleLegacyHiddenFilms();
  return _storedHiddenFilms(country);
}
// Pure localStorage write. The server round-trip is the CALLER's job now —
// each caller already knows exactly which title it hid/unhid (or that it
// cleared everything), which is what the granular per-title API needs; see
// hideFilmOnServer/unhideFilmOnServer/clearHiddenFilmsOnServer (`hidden-films-sync.js`) and
// their call sites (hideFilm/restoreFilm/showAllFilms).
function setHidden(titles, country) {
  _settleLegacyHiddenFilms();
  storeJson(_hiddenFilmsKey(country), titles);
}
