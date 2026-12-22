// The facts a filter pass decides from, and the predicates that decide with them, for the
// Filmy view (`_repertoireView`).
//
// Two passes run over the grid: `applyFilters` on the live DOM (reading the view's INDEX) and
// `applyFiltersForDay` on a throwaway clone, previewing the neighbouring day mid-swipe. They must
// reach the SAME verdict — the preview is what the release commits — so the facts and the
// predicates live here once instead of once per pass, with `readFilters`, the state they read. A slot's `time` ("HH:MM") is the view's
// `slotTime`, which the view reads at parse time, ahead of this bundle, and so passes in.

/* global badgeFormatMatch, getCastFilter, getCountryFilter, getDirectorFilter, getDisabledCinemas, getFormatFilter,
   getFromMinutes, getHidden, getSubmenuFilter, currentQuery, searchOriginDay */  // dates.js, filters.js, cinemas.js, hidden-films-store.js, search-day.js
/* exported badgeAllowed, badgeFacts, slotTokensOf, cardExcluded, cardFacts, dayPredicate, markOutside, needsBadgeLoop,
   outsideSearchedDay, filterPass, readFilters, shownDayValue */

// Per-card facts, parsed off the DOM. `buildIndex` caches them for the live
// grid; the preview parses them per pass (it has no index to cache in).
function cardFacts(col) {
  return {
    title:     col.dataset.title.toLowerCase(),
    rawTitle:  col.dataset.title,
    // The original title and its romanisation (`SearchTitles`, server-side): what the
    // search matches besides the title.
    searchTitles: (col.dataset.searchTitles || '').toLowerCase().split('|').filter(Boolean),
    // Sort key: the server-computed weighted rating average (0 when unrated).
    rating:    parseFloat(col.dataset.rating) || 0,
    countries: new Set((col.dataset.countries || '').split('|').filter(Boolean)),
    genres:    new Set((col.dataset.genres    || '').split('|').filter(Boolean)),
    directors: new Set((col.dataset.director || '').split(',').map(s => s.trim()).filter(Boolean)),
    cast:      new Set((col.dataset.cast     || '').split(',').map(s => s.trim()).filter(Boolean))
  };
}

// A slot's tokens as every filter reads them: one naming no dimension is 2D, and one naming no language version is
// `impliedVersion` where the country has one (Poland's NAP: Multikino tags only its dubbed slots). A version is any
// token outside NON_VERSION_TOKENS (`_sharedJsConfig`). The same rule as the server's `FilmTagPills.slotTokens` and
// the apps', held to `format-tag-pills.json`.
function slotTokensOf(format, impliedVersion) {
  const tokens = (format || '').split(' ').filter(Boolean);
  if (!tokens.includes('2D') && !tokens.includes('3D')) tokens.push('2D');
  if (impliedVersion && tokens.every(token => NON_VERSION_TOKENS.includes(token))) tokens.push(impliedVersion);
  return tokens;
}

// Per-slot facts. Re-reading dataset.format / re-parsing "HH:MM" on every
// pass adds up over ~1500 badges, and none of it ever changes.
function badgeFacts(badge, cinema, time) {
  const colon = time.indexOf(':');
  const room  = badge.dataset.room || '';
  return {
    time:    time,
    timeMin: colon > 0
      ? parseInt(time.slice(0, colon), 10) * 60 + parseInt(time.slice(colon + 1), 10)
      : -1,
    formats: new Set(slotTokensOf(badge.dataset.format, IMPLIED_VERSION)),
    // Pre-composed so the inner loop doesn't pay a string-concat per badge per
    // pass. Empty when the badge carries no `data-room` — those fall out of
    // view as soon as any room is picked (the filter is an include-list and
    // can't include "no room").
    roomKey: room ? (cinema + '|' + room) : ''
  };
}

// An unset submenu filter (null) constrains nothing; a set one is an
// include-list the card has to intersect.
function missesAll(filter, has) { return filter !== null && !filter.some(has); }

// The same, for an axis a film may list nothing on (genre, director, cast): a film listing none
// is never ruled out on it, as on the apps. Country is not one: a film with no country goes.
function missesAllListed(filter, facts) { return facts.size > 0 && missesAll(filter, v => facts.has(v)); }

// Decided per CARD — the whole card goes when it fails, without either pass
// looking at a single showtime.
function cardExcluded(state, card) {
  return state.hidden.has(card.rawTitle)
    || (state.query && !card.title.includes(state.query) && !card.searchTitles.some(t => t.includes(state.query)))
    || missesAll(state.countries, c => card.countries.has(c))
    || missesAllListed(state.genres,    card.genres)
    || missesAllListed(state.directors, card.directors)
    || missesAllListed(state.cast,      card.cast);
}

// Decided per SLOT. Skippable wholesale when no badge-level filter is on —
// see `needsBadgeLoop`, which is most passes.
function badgeAllowed(state, badge) {
  return (!state.hasFmt  || badgeFormatMatch(badge.formats, state.fmtTokens))
      && (!state.hasFrom || badge.timeMin < 0 || badge.timeMin >= state.fromMin)
      && (state.roomSet === null || (badge.roomKey && state.roomSet.has(badge.roomKey)));
}

function needsBadgeLoop(state) {
  return state.hasFmt || state.hasFrom || state.roomSet !== null;
}

// Decided per DAY. `value` is a `#date-filter` option (today/tomorrow/week/
// anytime) or an explicit YYYY-MM-DD; `bounds` the page's days (`dateBounds`), read once by the pass.
function dayPredicate(value, bounds) {
  const { today, tomorrow, in7Days } = bounds;
  if (value === 'today')    return d => d === today;
  if (value === 'tomorrow') return d => d === tomorrow;
  if (value === 'week')     return d => d >= today && d <= in7Days;
  if (/^\d{4}-\d{2}-\d{2}$/.test(value)) return d => d === value;
  return _ => true;
}

// The day the grid shows, as the `#date-filter` option value.
function shownDayValue() {
  return document.getElementById('date-filter')?.value || 'anytime';
}

// What one filter pass decides with, apart from the facts the cards and slots hold: `state` (`readFilters`),
// the `dateOk` predicate of `dayValue`, the `outside` predicate (only while every day shows) and whether any
// badge-level filter is on. Both passes -- the live grid's and a neighbour day's preview -- build theirs here.
function filterPass(state, dayValue, bounds) {
  return {
    state,
    dateOk:   dayPredicate(dayValue, bounds),
    outside:  dayValue === 'anytime' ? state.outsideDay : null,
    perBadge: needsBadgeLoop(state)
  };
}

// The days a search added: those outside the day the listing showed when the search began,
// while the search still shows every day. `null` when no day is to be drawn lighter.
function outsideSearchedDay(bounds) {
  const origin = typeof searchOriginDay === 'function' ? searchOriginDay() : null;
  if (origin === null) return null;
  const keep = dayPredicate(origin, bounds);
  return d => !keep(d);
}

// A day group outside the searched-from day, drawn lighter (only while the grid shows every day).
function markOutside(element, outside) {
  if (element.classList.contains('outside-day') !== outside) element.classList.toggle('outside-day', outside);
}

// Everything the user has chosen, read once per pass (`bounds`: the page's days, `dateBounds`).
function readFilters(bounds) {
  const fmtTokens = getFormatFilter();
  const fromMin   = getFromMinutes();
  const roomList  = getSubmenuFilter('room');
  return {
    query:     currentQuery().toLowerCase(),
    // While a search shows every day, the days it brought in that the listing was not on
    // (`searchOriginDay`, `search-day.js`) are drawn lighter; null when nothing is.
    outsideDay: outsideSearchedDay(bounds),
    hidden:    new Set(getHidden()),
    disabled:  new Set(getDisabledCinemas()),
    fmtTokens: fmtTokens,
    hasFmt:    fmtTokens.length > 0,
    fromMin:   fromMin,
    hasFrom:   fromMin !== null,
    roomSet:   roomList !== null ? new Set(roomList) : null,
    countries: getCountryFilter(),
    genres:    getSubmenuFilter('genre'),
    directors: getDirectorFilter(),
    cast:      getCastFilter()
  };
}
