// The picker's decisions, as pure functions the landing page and its tests read alike (the CommonJS export is inert in a
// browser): how a typed place name is folded, what a click or a locate result means, where a picked city goes, which
// level a back-tap returns to. What they decide, the page's inline script (`_landingScript`) does.
/* global module */
(function (root) {
  // Fold a place name to the form people actually type it in. Two folds,
  // because one is not enough once the list is not Polish.
  //
  // `fold` is the general one: lower-case, then drop every combining mark NFD
  // exposes. That covers ó ą ć ę ń ś ź ż, í á é ú ñ, ö ü ä — everything the
  // Polish, Spanish and German rosters carry except Ł, which has no decomposed
  // form, and ß, which has no mark to strip.
  function fold(s) {
    return (s || '').toLowerCase()
      .normalize('NFD').replace(/[̀-ͯ]/g, '')
      .replace(/ł/g, 'l').replace(/ß/g, 'ss');
  }

  // …and the German one, which a stripped fold gets WRONG. Nobody types
  // "koln": the umlaut expands, and the slug agrees — `/koeln/`, `/muenchen/`,
  // `/nuernberg/`. Stripping alone answers "koeln" with nothing. So expand
  // the umlauts first, then fold what is left the general way.
  function foldExpanded(s) {
    return fold((s || '').toLowerCase()
      .replace(/ä/g, 'ae').replace(/ö/g, 'oe').replace(/ü/g, 'ue'));
  }

  // A row answers to BOTH spellings, so one folded query reaches either:
  // "Köln" is indexed as "koln koeln" and found by köln, koln and koeln alike.
  function haystack(s) { return fold(s) + ' ' + foldExpanded(s); }

  // The group term(s) a query from THIS level can still reach, deepest
  // first — never more than the two a country's `groups` ever carry, and
  // fewer once a level is already drilled past (once a nation is picked,
  // "nation" no longer belongs in the box — only its counties and cities
  // are left to search for). Empty for a flat country (no `groups`) or
  // once drilled all the way to city rows.
  function searchLevels(groups, page) {
    if (!groups) return [];
    if (page.region === null) return groups.subregion ? [groups.region, groups.subregion] : [groups.region];
    if (page.subregion === null && groups.subregion) return [groups.subregion];
    return [];
  }

  // Picking the country already shown is a no-op — unless its pane never
  // came, when it is the way to ask again.
  function isRedundantPick(shownCode, code, paneArrived) { return code === shownCode && paneArrived; }

  // The drill state one level up — subregion first, then region — same one-tap-per-
  // level back as the apps' own back button; null at the top, where there is no back.
  function levelAbove(page) {
    if (page.subregion !== null) return { region: page.region, subregion: null };
    if (page.region !== null) return { region: null, subregion: null };
    return null;
  }

  // The back row and the trail ("Region — Subregion") the drill state calls for.
  function pickerHeader(page) {
    const parts = [page.region, page.subregion].filter(Boolean);
    return {
      backRowDisplay: page.region !== null ? 'flex' : 'none',
      subtitle: parts.join(' — '),
      subtitleDisplay: parts.length ? '' : 'none',
    };
  }

  // Where a picked city goes. On a country's own door, a city of ITS OWN navigates straight there. Any
  // other pick — a different country's city, a handed-off country's, or ANY city picked from the apex
  // (even one that happens to share the deployment's country code, since the apex isn't itself anybody's
  // city site) — crosses over through `crossCountryUrl`. A city whose pane never came goes nowhere.
  // `paneBaseUrl` is its country's pane's base URL, null with no pane.
  function cityDestination(city, paneBaseUrl, isApex, deploymentCode) {
    if (city.handoff) return { kind: 'cross', baseUrl: city.handoff };
    if (!isApex && city.country === deploymentCode) return { kind: 'home' };
    return paneBaseUrl ? { kind: 'cross', baseUrl: paneBaseUrl } : { kind: 'nowhere' };
  }

  // A click that is not a plain one — a modifier held, or not the primary button — is left to the browser.
  function isModifiedClick(event) {
    return event.metaKey || event.ctrlKey || event.shiftKey || event.altKey || event.button !== 0;
  }

  // What a click on the picker's rows means: nothing (not a row, or a place opened in a new
  // tab or window — its link is real), a place picked, or a heading drilled into (a search
  // hit may name another region than the one open, so it carries its own).
  function rowClickAction(event) {
    const row = event.target.closest('a.picker-item');
    if (!row) return { kind: 'ignore' };
    if (row.dataset.slug) return isModifiedClick(event) ? { kind: 'ignore' } : { kind: 'pick', row: row };
    return {
      kind: 'drill',
      region: row.dataset.region,
      subregion: row.dataset.subregion === undefined ? null : row.dataset.subregion,
    };
  }

  // What a tap on the country pills means: nothing, a country's own site (a handed-off country — its city
  // list, not a pane: a plain tap hands the session over on the way), or its pane.
  function pillClickAction(event) {
    const pill = event.target.closest('.picker-country-pill');
    if (!pill) return { kind: 'ignore' };
    if (!pill.hasAttribute('data-handoff')) return { kind: 'country', code: pill.dataset.country };
    return isModifiedClick(event) ? { kind: 'ignore' } : { kind: 'handoff', baseUrl: pill.dataset.baseUrl };
  }

  // The nearest place found: gone to; none, said so — or, when a pane that did not arrive might have
  // held it, the error, with a retry.
  function locateOutcome(nearest, allArrived) {
    if (nearest) return { kind: 'found', city: nearest };
    return { kind: allArrived ? 'nothingNearby' : 'incomplete' };
  }

  const api = {
    fold, foldExpanded, haystack, searchLevels, isRedundantPick, levelAbove, pickerHeader, cityDestination,
    isModifiedClick, rowClickAction, pillClickAction, locateOutcome,
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = api;
  if (root) root.PickerModel = api;
})(typeof window !== 'undefined' ? window : null);
