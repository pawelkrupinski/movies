import { test, expect } from '@playwright/test';

// The picker's decisions are pure functions the landing page and this test read alike, so exercise them
// directly in node: what a click means, which level a back-tap returns to, where a picked city goes.
const model = require('../../web/src/main/assets/js/pickerModel.js');

const plain = { metaKey: false, ctrlKey: false, shiftKey: false, altKey: false, button: 0 };
const row = (dataset: Record<string, string>) => ({ dataset });
const clickOn = (match: string, element: unknown, extra: object = {}) => ({
  ...plain, ...extra, target: { closest: (selector: string) => (selector === match ? element : null) },
});

test.describe('picker model', { tag: '@agnostic' }, () => {
  test('a query is folded to how places are typed, in both spellings', () => {
    expect(model.fold('Łódź')).toBe('lodz');
    expect(model.fold('Straße')).toBe('strasse');
    expect(model.haystack('Köln')).toBe('koln koeln');
    expect(model.haystack('München')).toBe('munchen muenchen');
  });

  test('picking the country already shown is redundant only once its pane is in', () => {
    expect(model.isRedundantPick('pl', 'pl', true)).toBe(true);
    expect(model.isRedundantPick('pl', 'pl', false)).toBe(false);
    expect(model.isRedundantPick('pl', 'uk', true)).toBe(false);
  });

  test('a query can still reach the group terms below the open level', () => {
    const uk = { region: 'nation', subregion: 'county' };
    expect(model.searchLevels(uk, { region: null, subregion: null })).toEqual(['nation', 'county']);
    expect(model.searchLevels(uk, { region: 'England', subregion: null })).toEqual(['county']);
    expect(model.searchLevels(uk, { region: 'England', subregion: 'Kent' })).toEqual([]);
    expect(model.searchLevels({ region: 'state' }, { region: null, subregion: null })).toEqual(['state']);
    expect(model.searchLevels({ region: 'state' }, { region: 'Texas', subregion: null })).toEqual([]);
    expect(model.searchLevels(undefined, { region: null, subregion: null })).toEqual([]);
  });

  test('back pops the subregion first, then the region, and is null at the top', () => {
    expect(model.levelAbove({ region: 'England', subregion: 'Kent' })).toEqual({ region: 'England', subregion: null });
    expect(model.levelAbove({ region: 'England', subregion: null })).toEqual({ region: null, subregion: null });
    expect(model.levelAbove({ region: null, subregion: null })).toBeNull();
  });

  test('the header shows the back row and the trail only once drilled', () => {
    expect(model.pickerHeader({ region: null, subregion: null }))
      .toEqual({ backRowDisplay: 'none', subtitle: '', subtitleDisplay: 'none' });
    expect(model.pickerHeader({ region: 'England', subregion: 'Kent' }))
      .toEqual({ backRowDisplay: 'flex', subtitle: 'England — Kent', subtitleDisplay: '' });
  });

  test('a picked city goes home, across, or nowhere', () => {
    const own = { country: 'pl', slug: 'krakow' };
    expect(model.cityDestination(own, null, false, 'pl')).toEqual({ kind: 'home' });
    expect(model.cityDestination(own, 'https://k.net', true, 'pl')).toEqual({ kind: 'cross', baseUrl: 'https://k.net' });
    expect(model.cityDestination({ country: 'uk', slug: 'leeds' }, 'https://s.cc', false, 'pl'))
      .toEqual({ kind: 'cross', baseUrl: 'https://s.cc' });
    expect(model.cityDestination({ country: 'uk', slug: 'leeds', handoff: 'https://h.net' }, null, false, 'pl'))
      .toEqual({ kind: 'cross', baseUrl: 'https://h.net' });
    expect(model.cityDestination({ country: 'uk', slug: 'leeds' }, null, false, 'pl')).toEqual({ kind: 'nowhere' });
  });

  test('a click on a row picks a place, drills a heading, and leaves modified clicks and strangers alone', () => {
    const place = row({ slug: 'krakow' });
    expect(model.rowClickAction(clickOn('a.picker-item', place))).toEqual({ kind: 'pick', row: place });
    for (const modifier of [{ metaKey: true }, { ctrlKey: true }, { shiftKey: true }, { altKey: true }, { button: 1 }]) {
      expect(model.rowClickAction(clickOn('a.picker-item', place, modifier))).toEqual({ kind: 'ignore' });
    }
    expect(model.rowClickAction(clickOn('a.picker-item', row({ region: 'England' }))))
      .toEqual({ kind: 'drill', region: 'England', subregion: null });
    expect(model.rowClickAction(clickOn('a.picker-item', row({ region: 'England', subregion: 'Kent' }), { metaKey: true })))
      .toEqual({ kind: 'drill', region: 'England', subregion: 'Kent' });
    expect(model.rowClickAction(clickOn('other', place))).toEqual({ kind: 'ignore' });
  });

  test('a tap on a pill opens its pane, or hands the session to its own site', () => {
    const pane = { dataset: { country: 'uk' }, hasAttribute: () => false };
    const handoff = { dataset: { country: 'pl', baseUrl: 'https://k.net' }, hasAttribute: (name: string) => name === 'data-handoff' };
    expect(model.pillClickAction(clickOn('.picker-country-pill', pane))).toEqual({ kind: 'country', code: 'uk' });
    expect(model.pillClickAction(clickOn('.picker-country-pill', handoff))).toEqual({ kind: 'handoff', baseUrl: 'https://k.net' });
    expect(model.pillClickAction(clickOn('.picker-country-pill', handoff, { ctrlKey: true }))).toEqual({ kind: 'ignore' });
    expect(model.pillClickAction(clickOn('other', pane))).toEqual({ kind: 'ignore' });
  });

  test('a locate finds the nearest place, says nothing is near, or says a pane is missing', () => {
    const city = { slug: 'krakow' };
    expect(model.locateOutcome(city, false)).toEqual({ kind: 'found', city });
    expect(model.locateOutcome(null, true)).toEqual({ kind: 'nothingNearby' });
    expect(model.locateOutcome(null, false)).toEqual({ kind: 'incomplete' });
  });
});
