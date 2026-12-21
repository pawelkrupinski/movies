// The page's display logic driven by the vector files of `test/resources/` that iOS and Android read too,
// for `PageJsBehaviourSpec`, as `window.__vectors`. Each call takes one case and answers what the page does.
/* global ALL_CINEMAS, applyLanguage, buildCinemaPanel, formatDateLabel, formatDateLabelShort, dateBounds, pageToday, onDateChange, toggleAllCinemas, searchOriginDay, pageState, badgeAllowed, cardExcluded, compareCards, dayPredicate */
(function () {
  function sel() { return document.getElementById('date-filter'); }

  window.__vectors = {
    // One step of a SearchDay case: type `step.query` while the listing shows `step.showing`, or pick a day.
    // Answers where the listing moved (null: stayed) and the day the search began from (null: none).
    searchDayStep: function (step) {
      var select = sel();
      var moveTo = null;
      if (step.pick) {
        select.value = select.value === 'week' ? 'today' : 'week';
        onDateChange();
      } else {
        select.value = step.showing;
        pageState.appliedDay = step.showing;
        var box = document.getElementById('search-input');
        box.value = step.query;
        box.dispatchEvent(new Event('input', { bubbles: true }));
        moveTo = select.value === step.showing ? null : select.value;
      }
      return JSON.stringify({ moveTo: moveTo, outsideOf: searchOriginDay() });
    },
    // Leave no search running, whatever an earlier case left.
    resetSearch: function () {
      pageState.searchOrigin = null;
      pageState.searchDayPicked = false;
      document.getElementById('search-input').value = '';
    },

    // The Filtry cinema panel of `catalog` ({cinemas, areas}) with `disabled` switched off. Answers each box's tri-state:
    // checked is on, indeterminate mixed, neither off.
    cinemaChecks: function (catalog, disabled) {
      window.__vectors.showCinemas(catalog, disabled);
      function state(box) { return box.checked ? 'on' : box.indeterminate ? 'mixed' : 'off'; }
      var cinemas = {};
      catalog.cinemas.forEach(function (c) {
        cinemas[c] = state(document.querySelector('#cinema-list input[data-cinema="' + CSS.escape(c) + '"]'));
      });
      var areas = {};
      document.querySelectorAll('.cinema-area-group').forEach(function (group) {
        areas[group.dataset.areaSlug] = state(group.querySelector('.cinema-area-toggle'));
      });
      return JSON.stringify({ all: state(document.getElementById('cinema-all')), cinemas: cinemas, areas: areas });
    },
    // The same panel after one toggle (`op` cinema | area | all): what `disabledCinemas` holds, sorted.
    cinemaToggle: function (catalog, disabled, op, target, enabled) {
      window.__vectors.showCinemas(catalog, disabled);
      function tick(box) { box.checked = enabled; box.dispatchEvent(new Event('change')); }
      if (op === 'cinema') tick(document.querySelector('#cinema-list input[data-cinema="' + CSS.escape(target) + '"]'));
      else if (op === 'area') tick(document.querySelector('.cinema-area-group[data-area-slug="' + target + '"] .cinema-area-toggle'));
      else toggleAllCinemas(enabled);
      return JSON.stringify(JSON.parse(localStorage.getItem('disabledCinemas')).sort());
    },
    showCinemas: function (catalog, disabled) {
      ALL_CINEMAS.length = 0;
      catalog.cinemas.forEach(function (c) { ALL_CINEMAS.push(c); });
      window.CINEMA_AREAS = catalog.areas;
      localStorage.setItem('disabledCinemas', JSON.stringify(disabled));
      buildCinemaPanel();
    },

    // A case of film-listing.json through the page's own predicates (filter-facts.js, filters.js), composed as
    // `applyFilters` composes them: the card's verdict, then each slot's day, cinema and time. The listing, in
    // the page's sort, as [{title, slots}]. The page keeps a submenu as an include list (null: all ticked), the
    // apps an exclusion set: the include list is every value the films carry less the excluded ones.
    listing: function (setting, films, today) {
      window.KINOWO_PINNED_TODAY = today;
      function include(excluded, values) {
        if (!excluded.length) return null;
        var universe = [];
        films.forEach(function (film) { values(film).forEach(function (v) { if (universe.indexOf(v) < 0) universe.push(v); }); });
        return universe.filter(function (v) { return excluded.indexOf(v) < 0; });
      }
      var from = setting.fromHour >= 0 ? setting.fromHour * 60 : null;
      var state = {
        query: (setting.query || '').trim().toLowerCase(),
        hidden: new Set(setting.hidden || []),
        countries: include(setting.excludedCountries || [], function (f) { return f.countries || []; }),
        genres: include(setting.excludedGenres || [], function (f) { return f.genres || []; }),
        directors: include(setting.excludedDirectors || [], function (f) { return f.directors || []; }),
        cast: include(setting.excludedCast || [], function (f) { return f.cast || []; }),
        hasFmt: false, hasFrom: from !== null, fromMin: from, roomSet: null,
      };
      var disabled = setting.disabledCinemas || [];
      var onDay = dayPredicate(setting.date || 'anytime', dateBounds());
      var shown = [];
      films.forEach(function (film, index) {
        var card = {
          title: film.title.toLowerCase(), rawTitle: film.title,
          searchTitles: (film.searchTitles || []).map(function (t) { return t.toLowerCase(); }),
          countries: new Set(film.countries), genres: new Set(film.genres), directors: new Set(film.directors), cast: new Set(film.cast),
        };
        if (cardExcluded(state, card)) return;
        var slots = [];
        film.showings.forEach(function (row) {
          if (!onDay(row.date) || disabled.indexOf(row.cinema) >= 0) return;
          row.times.forEach(function (time) {
            var minutes = parseInt(time.slice(0, 2), 10) * 60 + parseInt(time.slice(3), 10);
            if (badgeAllowed(state, { timeMin: minutes, formats: new Set(), roomKey: '' })) slots.push({ key: row.date + 'T' + time, text: row.date + '|' + row.cinema + '|' + time });
          });
        });
        if (!slots.length) return;
        var earliest = slots.map(function (s) { return s.key; }).sort()[0];
        shown.push({ title: film.title, slots: slots.map(function (s) { return s.text; }), earliest: earliest, rating: film.weighted || 0, idx: index });
      });
      shown.sort(function (a, b) { return compareCards(setting.sort || 'earliest', a, b); });
      return JSON.stringify(shown.map(function (f) { return { title: f.title, slots: f.slots }; }));
    },

    // The day header of `isoDate` in `language`, the year left off in `currentYear`.
    dateLabel: function (isoDate, language, currentYear) {
      window.KINOWO_PINNED_TODAY = currentYear + '-06-15';
      applyLanguage(language);
      return formatDateLabel(isoDate, pageToday());
    },

    // The short day label of `isoDate` in `language` (the custom-date option's), which the apps do not show.
    dateLabelShort: function (isoDate, language) {
      applyLanguage(language);
      return formatDateLabelShort(isoDate);
    },
  };
})();
