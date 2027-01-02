// Keeping a signed-in visitor's language pick in step with the account: the debounced push, the
// unload flush, and the reconcile at boot.

/* global pageState */  // page-state.js
/* global mountPrefix */  // city.js
/* global accountWriteRoute, isLoggedIn, sessionUnconfirmed */  // auth.js
/* global forgetStored, readStoredFlag, storeFlag */  // local-store.js
/* global sendRequest */  // network.js
/* exported forgetPendingLanguage, languagePushOutcome, languageSettlement, reconcileLanguage, scheduleServerSync */

// `language` (the picked UI language, `kinowo_lang` — see `i18n.js`) rides
// the LEGACY `/api/me/state` document instead — there's no granular
// endpoint for a single scalar pick, only for the two sets it used to
// share that document with. It skips the hidden films' per-country
// union/authoritative dance (`hidden-films-sync.js`) entirely (see
// `reconcileLanguage` for why) but keeps the debounced-push machinery below, narrowed to a
// `language`-only body now that hiddenFilms/disabledCinemas both left it.
// A language pick the account has not confirmed yet — its debounced push is
// still waiting, it failed, or the page was offline. Persisted so the next
// signed-in load pushes it instead of adopting the account's OLDER pick over
// it (see `reconcileLanguage`); forgotten on a confirmed sign-out, with the
// hidden-films writes owed. Mirrors the apps' `pendingLanguagePush`.
const PENDING_LANGUAGE_KEY = 'kinowo_lang_pending';
// The visitor's own pick, as `i18n.js` stores it.
const LANGUAGE_KEY = 'kinowo_lang';
function _pendingLanguage() { return readStoredFlag(PENDING_LANGUAGE_KEY); }
// The account just left (a confirmed sign-out) is owed no pick any more.
function forgetPendingLanguage() { _setPendingLanguage(null); }
function _setPendingLanguage(lang) {
  if (lang) storeFlag(PENDING_LANGUAGE_KEY, lang); else forgetStored(PENDING_LANGUAGE_KEY);
}

// Whether a language push was refused for good: only a 400, which is what
// `UserStateController.put` answers for a language it does not know. Same
// reasoning as `_hiddenFilmsWriteRefused`, and the same rule as both apps'
// `LanguagePushRefused`.
function _languagePickRefused(status) { return status === 400; }

// A pick on a page that could not confirm the session (offline) is only owed: the next signed-in load pushes it.
function scheduleServerSync() {
  switch (accountWriteRoute(isLoggedIn(), sessionUnconfirmed())) {
    case 'send': _sendPickSoon(); break;
    case 'owe': _owePick(); break;
  }
}
function _owePick() { _setPendingLanguage(readStoredFlag(LANGUAGE_KEY)); }
// Long enough that a rapid run of picker clicks folds into one PUT.
const LANGUAGE_PUSH_DEBOUNCE_MS = 400;
function _sendPickSoon() {
  _owePick();
  clearTimeout(pageState.serverSyncTimer);
  pageState.serverSyncTimer = setTimeout(pushStateToServer, LANGUAGE_PUSH_DEBOUNCE_MS);
}

// Called for a pick (`onLanguageChange` in i18n.js, via the debounce in
// `scheduleServerSync` above), by `reconcileLanguage`, and by the unload flush
// below — hiddenFilms/disabledCinemas both left this mechanism, so the body
// carries `language` alone now. `language` rides along only
// when THIS device has an explicit pick — never the resolved default a
// visitor never chose, which would otherwise stamp e.g. "pl" onto the
// account the first time a logged-in Polish visitor merely loads a page,
// and then force Polish on them on an English deployment they sign into
// next.
//
// One push on the wire at a time, each reading the pick current when it goes:
// two concurrent PUTs can land in either order and leave the account on the
// older pick (the apps' `sendPendingLanguage`). The unload flush alone goes
// straight out — nothing chained behind a response runs once the page is gone.
//
// Each chained push gives up after LANGUAGE_PUSH_TIMEOUT_MS: one that hangs would
// otherwise hold every later pick behind it for the life of the page. Given up is
// "not confirmed", like offline — the pick stays pending and the next push or
// reconcile resends it.
const LANGUAGE_PUSH_TIMEOUT_MS = 10000;
function pushStateToServer() {
  pageState.serverSyncTimer = 0;
  pageState.languagePush = pageState.languagePush.then(() => _sendLanguage(false));
  return pageState.languagePush;
}
function _sendLanguage(keepalive) {
  const lang = readStoredFlag(LANGUAGE_KEY);
  if (!lang) return; // nothing left to push
  return sendRequest(mountPrefix() + '/api/me/state', {
    method:  'PUT',
    headers: { 'Content-Type': 'application/json' },
    // `keepalive` lets the request outlive an unloading document so the
    // pagehide flush below isn't dropped mid-navigation.
    keepalive: keepalive,
    body:    JSON.stringify({ language: lang })
  }, LANGUAGE_PUSH_TIMEOUT_MS)
    .then(resp => _settlePush(resp, lang))
    .catch(e => console.warn('kinowo: language pick not sent, the next reconcile resends it', e));   // offline or timed out
}

// What a finished push of `sent` means, `pending` being the pick the account is still owed now:
// `landed` — the account holds it, unless a newer pick is already owed (`owed`);
// `refused` — for good (a language this server does not know): it can never land, so stop owing it;
// anything else is `owed`, to be resent.
function languagePushOutcome(resp, pending, sent) {
  if (pending !== sent) return 'owed';
  if (resp.ok) return 'landed';
  return _languagePickRefused(resp.status) ? 'refused' : 'owed';
}

function _settlePush(resp, sent) {
  switch (languagePushOutcome(resp, _pendingLanguage(), sent)) {
    case 'landed': _setPendingLanguage(null); break;
    case 'refused': _dropRefusedPick(); break;
  }
}
// Take the account's pick instead, without pushing this one back, which is what was just refused.
function _dropRefusedPick() {
  _setPendingLanguage(null);
  reconcileLanguage({ adoptOnly: true });
}

// Flush a still-pending debounced language push synchronously as the page
// goes away — a pick made <400ms before a navigation must still reach the
// server. Runs on pagehide and on tab-hide (the reliable signals;
// beforeunload is unreliable on mobile). Only a signed-in page ever arms the timer.
function flushServerSync() {
  if (!pageState.serverSyncTimer) return;
  clearTimeout(pageState.serverSyncTimer);
  pageState.serverSyncTimer = 0;
  _sendLanguage(true);
}
window.addEventListener('pagehide', flushServerSync);
document.addEventListener('visibilitychange', () => {
  if (document.visibilityState === 'hidden') flushServerSync();
});

// `language` reconciles independently of `bootMergeFromServer` (`hidden-films-sync.js`) —
// deliberately a SEPARATE fetch, not a field read off that call's response:
// the granular hidden-films endpoint's body is `{"hiddenFilms": […]}` only,
// it never carries `language`, so reading it off `remote` there would
// silently never fire. Also a single pick, not a set, so it skips the
// union / migration-flag dance `bootMergeFromServer` needs entirely —
// there is no "removed on another device" case a blind overwrite could
// wrongly resurrect, so every reconcile (first or not) uses the same
// rule: the ACCOUNT's explicit pick wins whenever it has one (restored on
// login, per spec); otherwise this device's own explicit pick, if any,
// becomes the account's. Tested separately from the two hiddenFilms
// reconcile tests so a change to one never masks a regression in the
// other.
async function reconcileLanguage({ adoptOnly = false } = {}) {
  if (!isLoggedIn()) return;
  // A pick the account has not confirmed is newer than anything it holds:
  // push it rather than let the account's value overwrite it.
  if (_pendingLanguage()) return pushStateToServer();
  try {
    const resp = await sendRequest(mountPrefix() + '/api/me/state', { headers: { 'Accept': 'application/json' } });
    if (!resp.ok) return;
    _settleLanguage(decodeAccountLanguage(await resp.json()), adoptOnly);
  } catch (e) { console.warn('kinowo: could not read the account\'s language', e); }   // localStorage is still usable
}

// `/api/me/state`'s language pick, '' when the account has none.
function decodeAccountLanguage(body) { return typeof body.language === 'string' ? body.language : ''; }

// What a reconcile does with the account's pick against this device's own: `push` a pick still owed to the account
// (`pending`: made while the fetch was out, newer than its answer), else `adopt` the account's (it wins whenever it
// has one), `push` this device's own pick to the account (it has none, and we are not only adopting), or `keep`.
function languageSettlement(accountLanguage, localLanguage, adoptOnly, pending) {
  if (pending) return 'push';
  if (accountLanguage && accountLanguage !== localLanguage) return 'adopt';
  if (!accountLanguage && localLanguage && !adoptOnly) return 'push';
  return 'keep';
}

function _settleLanguage(accountLanguage, adoptOnly) {
  switch (languageSettlement(accountLanguage, readStoredFlag(LANGUAGE_KEY), adoptOnly, _pendingLanguage())) {
    case 'adopt': _adoptLanguage(accountLanguage); break;
    case 'push': pushStateToServer(); break;
  }
}
function _adoptLanguage(language) {
  storeFlag(LANGUAGE_KEY, language);
  if (typeof window.applyLanguage === 'function') window.applyLanguage(language);
}
