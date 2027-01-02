import { test, expect } from '@playwright/test';

// The admin pages' shared helpers are plain functions the pages read as globals and this test reads through
// the CommonJS export, so exercise them directly in node: the links a question's text and a listing key become.
const { answerUrl, keyFields, tmdbUrl, jsonOrThrow } = require('../../web/src/main/assets/js/adminText.js');

test.describe('admin text helpers', { tag: '@agnostic' }, () => {
  test('a question names the page it asks: a record, a title search, or the url itself', () => {
    expect(answerUrl('imdb|record|tt0133093')).toBe('https://www.imdb.com/title/tt0133093/');
    expect(answerUrl('tmdb|record|603')).toBe(tmdbUrl('603'));
    expect(answerUrl('filmweb|title|The Matrix')).toBe('https://www.filmweb.pl/search#/film?query=The%20Matrix');
    expect(answerUrl('poster|record|https://img.example/p.jpg')).toBe('https://img.example/p.jpg');
  });

  test('a question with no subject, an unknown site or an unknown kind has no page', () => {
    expect(answerUrl('imdb|record|')).toBeNull();
    expect(answerUrl('unknown|record|x')).toBeNull();
    expect(answerUrl('imdb|other|x')).toBeNull();
  });

  test('a listing key at the end of a line is read field by field', () => {
    expect(keyFields('node Native(Cinema,https://c.example/p,Matrix)'))
      .toEqual({ at: 5, fields: [['venue', 'Cinema'], ['page', 'https://c.example/p'], ['title', 'Matrix']] });
    expect(keyFields('Native(Cinema,12,Matrix)').fields).toEqual([['venue', 'Cinema'], ['id', '12'], ['title', 'Matrix']]);
    expect(keyFields('x Published(Cinema,Matrix,Some(1999),Set(Wachowski))').fields)
      .toEqual([['venue', 'Cinema'], ['title', 'Matrix'], ['year', '1999'], ['directors', 'Wachowski']]);
    expect(keyFields('Published(Cinema,Matrix,None,Set())').fields).toEqual([['venue', 'Cinema'], ['title', 'Matrix']]);
    expect(keyFields('no key here')).toBeNull();
  });

  test('a response is its JSON as the decoder reads it, or an HTTP error', async () => {
    const decode = (body: { a: number }) => `a=${body.a}`;
    expect(await jsonOrThrow({ ok: true, json: async () => ({ a: 1 }) }, decode)).toBe('a=1');
    await expect(jsonOrThrow({ ok: false, status: 503 }, decode)).rejects.toThrow('HTTP 503');
  });
});
