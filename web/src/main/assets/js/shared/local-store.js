// Reading and writing the device's own storage: JSON lists in localStorage, the legacy cookies they
// moved out of, and the plain flags the one-off hints keep.

/* exported forgetSessionFlag, forgetStored, forgetStoredWithPrefix, readSessionFlag, readStoredFlag, readStoredJson,
   storeCookie, storeFlag, storeJson, storeSessionFlag */

// ── Hidden-films + disabled-cinemas storage ───────────────────────────────
//
// Backed by localStorage, with one-time migration from the legacy
// cookie-based storage. Cookies were silently failing once `hiddenFilms`
// grew past the ~4 KB per-cookie budget (cumulative with Play's session
// cookie + `disabledCinemas`); the symptom was "click X, card stays
// visible" — setHidden's write was being dropped by the browser.
//
// localStorage has a ~5 MB origin budget, doesn't get sent with every
// request, and works the same across browsers.

function readStoredJson(key) {
  try {
    const raw = localStorage.getItem(key);
    if (raw === null) return null;
    return JSON.parse(raw);
  } catch { return null; }
}

function storeJson(key, value) {
  try { localStorage.setItem(key, JSON.stringify(value)); } catch {}
}

function _cookieRead(name) {
  const match = document.cookie.match(new RegExp('(?:^|;\\s*)' + name + '=([^;]*)'));
  try { return match ? JSON.parse(decodeURIComponent(match[1])) : null; } catch { return null; }
}

function _cookieClear(name) {
  document.cookie = name + '=; expires=Thu, 01 Jan 1970 00:00:00 GMT; path=/; SameSite=Lax';
}

// One-shot migration: if localStorage is empty and the legacy cookie has a
// value, lift it across and drop the cookie. Runs once per key; subsequent
// page loads find localStorage already populated.
function _migrate(key) {
  if (readStoredJson(key) !== null) return;
  const legacy = _cookieRead(key);
  if (legacy !== null) {
    storeJson(key, legacy);
    _cookieClear(key);
  }
}
_migrate('hiddenFilms');
_migrate('disabledCinemas');

function readStoredFlag(k) { try { return localStorage.getItem(k); } catch (e) { return null; } }
function storeFlag(k, v) { try { localStorage.setItem(k, v); } catch (e) { /* private mode — skip */ } }
function forgetStored(k) { try { localStorage.removeItem(k); } catch (e) { /* private mode — skip */ } }
// Every stored key starting with one of `prefixes`: a per-country family of keys, all at once.
function forgetStoredWithPrefix(...prefixes) {
  try {
    Object.keys(localStorage)
      .filter(k => prefixes.some(prefix => k.indexOf(prefix) === 0))
      .forEach(k => localStorage.removeItem(k));
  } catch (e) { /* private mode — skip */ }
}

// The same flags for this tab alone (`sessionStorage`), which private-mode Safari throws on rather than answering null.
function readSessionFlag(k) { try { return sessionStorage.getItem(k); } catch (e) { return null; } }
function storeSessionFlag(k, v) { try { sessionStorage.setItem(k, v); } catch (e) { /* no storage — skip */ } }
function forgetSessionFlag(k) { try { sessionStorage.removeItem(k); } catch (e) { /* no storage — skip */ } }

// A year-long cookie `name=value` for `path`.
function storeCookie(name, value, path) {
  document.cookie = name + '=' + value + ';path=' + path + ';max-age=' + (60 * 60 * 24 * 365);
}
