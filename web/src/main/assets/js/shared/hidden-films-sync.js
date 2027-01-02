// Keeping a signed-in visitor's hidden films in step with the account, per country: each write,
// the ones still owed, and the reconcile at boot.

/* global pageState */  // page-state.js
/* global currentCountryCode, mountPrefix */  // city.js
/* global updateFormatButton */  // filters.js
/* global getHidden, hiddenFilmsUnion, setHidden */  // hidden-films-store.js
/* global accountWriteRoute, isLoggedIn, sessionUnconfirmed, whoIsLookingIsUnknown */  // auth.js
/* global forgetPendingLanguage */  // language-sync.js
/* global sendRequest */  // network.js
/* global decodeNames, forgetStored, forgetStoredWithPrefix, readStoredFlag, readStoredJson, storeFlag, storeJson */  // local-store.js
/* exported bootMergeFromServer, clearHiddenFilmsOnServer, hiddenFilmsAnswerUse, hiddenFilmsBootRoute, hiddenFilmsMerge,
   hiddenFilmsReadHeaders, hiddenFilmsValidatorsVouch, hiddenFilmsWriteOutcome, hideFilmOnServer, pendingAfterWrite,
   unhideFilmOnServer */

// ── Server sync for logged-in users ──────────────────────────────────────
//
// HIDDEN FILMS ONLY — disabledCinemas stopped being a server-synced field
// (it's device-local now, see `setDisabledCinemas`) and this module never
// touches `/api/me/state` at all (neither read nor write) — that endpoint
// now carries only the language pick (`language-sync.js`).
//
// The granular per-country API (`GET`/`PUT`/`DELETE
// /api/me/:country/hidden-films(/:title)`) replaces the old single bulk
// PUT. Each hide/unhide is its own idempotent per-title request, fired
// IMMEDIATELY from the call site that already knows which title changed
// (hideFilm/restoreFilm/showAllFilms) — there is no debounce, because
// there is nothing left to batch: the old 400ms window existed only to
// fold a burst of toggles into one shared PUT body, and a per-title
// request has no body to share.
//
// The boot/country-switch reconcile is two-phase PER COUNTRY, gated by a
// per-country "migrated" flag:
//
//   • FIRST reconcile for a country (flag unset): union local + server,
//     then PUT every LOCAL-ONLY title individually (there is no bulk
//     write any more) so anything set while anonymous, or on another
//     country's session, migrates up. Flag set.
//   • EVERY reconcile after that (flag set): the SERVER is authoritative
//     for that country — a 200 replaces localStorage with its set (what
//     makes a removal STICK: a blind union could only ever add, so it
//     resurrected anything just removed on the next navigation); a 304
//     means nothing changed, so localStorage — already current — is left
//     alone.
//
// A per-country ETag/Last-Modified is cached so the 304 path actually
// fires, and a successful WRITE also refreshes them from its own response
// headers — no need to wait for the next fetch to warm the cache. The local
// list is per country too (`hiddenFilms:<cc>`, see `getHidden`), so a 304
// only has to vouch for this country's own list. Validators are sent only
// when both hold:
//   • the country is already synced (a first reconcile must see the body to
//     union it — replaying a validator from a PREVIOUS login used to 304
//     straight past the migration);
//   • no write since the last exchange failed — a failed write forgets the
//     validators, so the next reconcile takes the server's answer.
//
// A write that failed is not lost with it: it is remembered as PENDING
// (`hiddenFilmsPending:<country>`, one op per title) and replayed over the
// server's list at the next full reconcile, then sent again — until it
// lands, or the server refuses it for good (`_hiddenFilmsWriteRefused`).
// While any is pending, a successful write's validators are not kept: they
// describe a server list the local one is still ahead of.
//
// Every per-country flag, and every pending op, is cleared whenever a page
// renders anonymous (logout / expired session) — as `/api/me` says, not merely
// because it could not be reached (offline keeps them, and queues the edits
// made meanwhile as pending too) — so the next login migrates
// this device's current picks afresh, exactly as the old single flag did.
//

// Whether a hidden-films write was refused for good: only the controller's own
// refusals — 400 (over-long title, unknown country) and 413 (full bucket).
// Anything else may land if sent again; a 403 in particular is as likely a
// Cloudflare challenge in front of the app as anything the app said. Same
// rule as both apps' `HiddenFilmsWriteRefused`.
function _hiddenFilmsWriteRefused(status) { return status === 400 || status === 413; }

// What a finished write means: `landed`; `refused` for good, so it is not worth replaying; anything else `owed`, to be
// sent again. The hidden films' twin of `languagePushOutcome`.
function hiddenFilmsWriteOutcome(resp) {
  if (resp.ok) return 'landed';
  return _hiddenFilmsWriteRefused(resp.status) ? 'refused' : 'owed';
}

function _hiddenFilmsSyncedKey(country)     { return 'hiddenFilmsSynced:' + country; }
function _hiddenFilmsEtagKey(country)       { return 'hiddenFilmsEtag:' + country; }
function _hiddenFilmsLastModifiedKey(country) { return 'hiddenFilmsLastModified:' + country; }
function _hiddenFilmsPendingKey(country)    { return 'hiddenFilmsPending:' + country; }

// Pending writes for `country`: `[[method, title], …]`, `title` null for a
// clear (as every write here names one). At most one per title, the latest; a clear supersedes them all.
function _pendingHiddenFilms(country) {
  return readStoredJson(_hiddenFilmsPendingKey(country), decodePendingWrites) || [];
}
// The stored pending writes, `[method, title]` pairs.
function decodePendingWrites(value) {
  if (!Array.isArray(value)) throw new Error('stored pending writes are not a list');
  return value.filter(op => Array.isArray(op) && typeof op[0] === 'string');
}
// The account's hidden titles, as `/api/me/:country/hidden-films` answers them.
function decodeHiddenFilms(body) { return decodeNames(body.hiddenFilms || []); }
function _setPendingHiddenFilms(country, ops) {
  if (ops.length) storeJson(_hiddenFilmsPendingKey(country), ops);
  else forgetStored(_hiddenFilmsPendingKey(country));
}
function _settlePending(country, method, title, stillPending) {
  _setPendingHiddenFilms(country, pendingAfterWrite(_pendingHiddenFilms(country), method, title, stillPending));
}
// The pending writes once a write of `title` settled: its own op, if it is `stillPending`, replaces any earlier one of
// the same title, and a clear (`title` null) every one.
function pendingAfterWrite(ops, method, title, stillPending) {
  const others = title === null ? [] : ops.filter(op => op[1] !== title);
  return stillPending ? others.concat([[method, title]]) : others;
}
// The server's list with the pending ops played over it, in order.
function _withPending(list, ops) {
  return ops.reduce((acc, [method, title]) =>
    title === null ? [] : method === 'PUT' ? [...new Set([...acc, title])] : acc.filter(t => t !== title), list);
}

// The country's list, or (`title` not null) one title in it.
function _hiddenFilmsUrl(country, title) {
  const base = mountPrefix() + '/api/me/' + country + '/hidden-films';
  return title === null ? base : base + '/' + encodeURIComponent(title);
}

// A successful write's response is the SAME shape a fetch's 200 is (see
// UserStateController.respondWithHiddenFilms server-side) — cache its
// validators so the next fetch/country-switch can 304 off it.
function _storeHiddenFilmsValidators(country, resp) {
  const etag = resp.headers.get('ETag');
  const lastModified = resp.headers.get('Last-Modified');
  if (etag) storeFlag(_hiddenFilmsEtagKey(country), etag);
  if (lastModified) storeFlag(_hiddenFilmsLastModifiedKey(country), lastModified);
}

function _forgetHiddenFilmsValidators(country) {
  forgetStored(_hiddenFilmsEtagKey(country));
  forgetStored(_hiddenFilmsLastModifiedKey(country));
}

function _editCount(country) { return pageState.hiddenFilmsEdits[country] || 0; }
// The country's last write, once it has settled.
function _lastHiddenFilmsWrite(country) { return pageState.hiddenFilmsWrites[country] || Promise.resolve(); }

// Whether a landed write's validators vouch for the server's list as of that write: only when `answer` (the list it
// answered with, null when unreadable) is exactly the `local` list and no more writes are owed. Otherwise (another
// device changed it, or more writes are owed) the next reconcile would 304 onto a list this page does not hold.
// Mirrors the apps' `sendPendingChanges`.
function hiddenFilmsValidatorsVouch(answer, local, pendingCount) {
  const mirrors = answer !== null && answer.length === local.length && answer.every(t => local.includes(t));
  return mirrors && pendingCount === 0;
}

// The one request shape every hiddenFilms write shares, `title` null for a clear. A write that never
// landed (offline, 401, 5xx) leaves localStorage ahead of the server, so the
// cached validators stop describing it — forget them, and the next
// reconcile takes the server's answer instead of 304-ing onto the drift.
function _writeHiddenFilms(method, country, title) {
  country = country || currentCountryCode();
  pageState.hiddenFilmsEdits[country] = _editCount(country) + 1;
  switch (accountWriteRoute(isLoggedIn(), sessionUnconfirmed())) {
    case 'owe': return _unlandedHiddenFilmsWrite(country, method, title, true);
    case 'drop': return;
  }
  // One write at a time per country, in the order they were made: two
  // concurrent requests may reach the server either way round, and a clear
  // landing after the hide made just behind it wipes that hide.
  const sent = _lastHiddenFilmsWrite(country)
    .then(() => sendRequest(_hiddenFilmsUrl(country, title), { method: method }))
    .then(resp => _settleHiddenFilmsWrite(resp, method, country, title))
    .catch(e => {
      console.warn('kinowo: hidden-films write not sent, still owed', e);
      return _unlandedHiddenFilmsWrite(country, method, title, true);
    });
  pageState.hiddenFilmsWrites[country] = sent;
  return sent;
}

// A write the account does not have: the validators no longer describe the local list, and the write stays owed
// (`retry`) or, refused for good, is dropped.
function _unlandedHiddenFilmsWrite(country, method, title, retry) {
  _forgetHiddenFilmsValidators(country);
  _settlePending(country, method, title, retry);
}

async function _settleHiddenFilmsWrite(resp, method, country, title) {
  switch (hiddenFilmsWriteOutcome(resp)) {
    case 'refused': return _unlandedHiddenFilmsWrite(country, method, title, false);
    case 'owed': return _unlandedHiddenFilmsWrite(country, method, title, true);
  }
  _settlePending(country, method, title, false);
  await _rememberHiddenFilmsValidators(resp, country);
}

// A landed write's answer carries the account's list: keep the validators only while it vouches for the local one.
async function _rememberHiddenFilmsValidators(resp, country) {
  const answer = await _answeredHiddenFilms(resp);
  if (hiddenFilmsValidatorsVouch(answer, getHidden(country), _pendingHiddenFilms(country).length)) {
    _storeHiddenFilmsValidators(country, resp);
  } else _forgetHiddenFilmsValidators(country);
}

// The list a landed write answered with, null when it does not read.
async function _answeredHiddenFilms(resp) {
  try { return decodeHiddenFilms(await resp.json()); }
  catch (e) { console.warn('kinowo: unreadable hidden-films answer', e); return null; }
}

function hideFilmOnServer(title, country)   { _writeHiddenFilms('PUT', country, title); }
function unhideFilmOnServer(title, country) { _writeHiddenFilms('DELETE', country, title); }
function clearHiddenFilmsOnServer(country)  { _writeHiddenFilms('DELETE', country, null); }

// What a boot does: `wait` when this page cannot tell who is looking (signed out only because `/api/me` could not be
// asked: nothing here is known to be over, so nothing is forgotten either), `forget` the account's sync state of a
// page that is anonymous, or `sync` with the account.
function hiddenFilmsBootRoute(whoIsUnknown, loggedIn) {
  if (whoIsUnknown) return 'wait';
  return loggedIn ? 'sync' : 'forget';
}

async function bootMergeFromServer(attempt = 0) {
  switch (hiddenFilmsBootRoute(whoIsLookingIsUnknown(), isLoggedIn())) {
    case 'forget': return _forgetAccountSyncState();
    case 'sync': return _syncHiddenFilms(currentCountryCode(), attempt);
  }
}

// One fetch of the account's list for `country` (conditional once synced), its answer then put to its use.
function _syncHiddenFilms(country, attempt) {
  const edits = _editCount(country);
  const firstSync = readStoredFlag(_hiddenFilmsSyncedKey(country)) !== '1';
  return sendRequest(_hiddenFilmsUrl(country, null), { headers: _hiddenFilmsReadHeaders(country, firstSync) })
    .then(resp => _useHiddenFilmsAnswer(country, resp, { edits, firstSync, attempt }))
    .catch(e => console.warn('kinowo: could not sync the hidden films', e));   // localStorage is still usable
}

// What a fetched answer is good for: nothing, when it is a 304 (`remote` null: unchanged, so localStorage is already
// current); `askAgain` when the visitor edited while it was out — the edit is in the local list but maybe not in the
// answer, which replacing the list with would undo on screen, so ask again once the writes queued meanwhile have
// gone; else `merge`.
function hiddenFilmsAnswerUse(remote, editsBefore, editsNow) {
  if (remote === null) return 'unchanged';
  return editsNow === editsBefore ? 'merge' : 'askAgain';
}

async function _useHiddenFilmsAnswer(country, resp, asked) {
  const remote = resp.ok ? decodeHiddenFilms(await resp.json()) : null;
  switch (hiddenFilmsAnswerUse(remote, asked.edits, _editCount(country))) {
    case 'unchanged': return;
    case 'askAgain': return _mergeAgainAfterWrites(country, asked.attempt);
  }
  _storeHiddenFilmsValidators(country, resp);
  _mergeServerHiddenFilms(country, remote, asked.firstSync);
  applyFilters();
  updateFormatButton();   // the merged hidden set may light or clear the funnel
}

// At most three times: a visitor cannot keep editing faster than a round trip for long.
async function _mergeAgainAfterWrites(country, attempt) {
  if (attempt >= 3) return;
  await _lastHiddenFilmsWrite(country);
  return bootMergeFromServer(attempt + 1);
}

// Anonymous (incl. just-logged-out): re-arm migration for EVERY country
// so the next login carries this device's current local picks up
// exactly once, and drop writes owed to the account just left.
function _forgetAccountSyncState() {
  forgetStoredWithPrefix(_hiddenFilmsSyncedKey(''), _hiddenFilmsPendingKey(''));
  forgetPendingLanguage();
}

function _hiddenFilmsReadHeaders(country, firstSync) {
  return hiddenFilmsReadHeaders(firstSync, readStoredFlag(_hiddenFilmsEtagKey(country)),
                                readStoredFlag(_hiddenFilmsLastModifiedKey(country)));
}
// After the first sync, the server's list is asked for only if it changed since the last answer: by its ETag, else by
// its Last-Modified.
function hiddenFilmsReadHeaders(firstSync, etag, lastModified) {
  const headers = { 'Accept': 'application/json' };
  if (firstSync) return headers;
  if (etag) headers['If-None-Match'] = etag;
  else if (lastModified) headers['If-Modified-Since'] = lastModified;
  return headers;
}

// A first sync unions this country's local list in; after that the
// server's list replaces it (server authoritative, so removals
// propagate). Either way the writes this device still owes (see the
// comment at the top) are played over the result and sent again — in
// order, as every write is (see `_writeHiddenFilms`) — and only then
// does the union migrate up what the list holds that the server does
// not (there is no bulk write any more). A first sync with writes owed
// is a page that could not reach the server before: without them the
// union would bring back what they removed. `setHidden` is a pure
// local write, so nothing is sent back out from here but the above.
function _mergeServerHiddenFilms(country, serverList, firstSync) {
  const pending = _pendingHiddenFilms(country);
  const merged  = hiddenFilmsMerge(getHidden(country), serverList, pending, firstSync);
  setHidden(merged.list, country);
  pending.forEach(([method, title]) => _writeHiddenFilms(method, country, title));
  merged.localOnly.forEach(title => hideFilmOnServer(title, country));
  storeFlag(_hiddenFilmsSyncedKey(country), '1');
}

// The list a sync leaves (`list`, sorted) and the titles it still has to migrate up (`localOnly`): a first sync's
// union of the `local` list and the server's, else the server's alone, with the `pending` writes played over it.
function hiddenFilmsMerge(local, serverList, pending, firstSync) {
  const server = serverList || [];
  const list = _withPending(firstSync ? hiddenFilmsUnion(local, server) : server, pending).sort();
  return { list, localOnly: firstSync ? list.filter(t => !server.includes(t)) : [] };
}
