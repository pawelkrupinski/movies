import { test, expect } from '@playwright/test';

// The review page's "own answer" preview is a pure function shared by the browser and this
// test, so exercise it directly in node. Its answers are the server's FilmRef.parse's
// (ReviewPageSpec checks the live box against it); this pins the shapes in one place.
const { parseRef } = require('../../web/src/main/assets/js/filmRef.js');

test.describe('review page film reference preview', { tag: '@agnostic' }, () => {
  const cases: Array<[string, string | null]> = [
    ['', null],
    ['tt0133093', 'imdb:tt0133093'],
    ['Q83495', 'wikidata:Q83495'],
    ['0603', 'tmdb:603'],
    ['tmdb:0603', 'tmdb:603'],
    ['filmweb:0012345', 'filmweb:12345'],
    ['rt:m/the_matrix', 'rt:m/the_matrix'],
    ['IMDB:tt0133093', 'imdb:tt0133093'],
    ['imdb:nonsense', null],
    ['constructor:5', null],
    ['unknown:5', null],
    ['https://www.themoviedb.org/movie/603-the-matrix', 'tmdb:603'],
    ['m.imdb.com/title/tt0133093/', 'imdb:tt0133093'],
    ['https://www.filmweb.pl/film/Matrix-1999-1060', 'filmweb:1060'],
    ['https://www.wikidata.org/wiki/Q83495', 'wikidata:Q83495'],
    ['https://www.wikidata.org/entity/Q83495', 'wikidata:Q83495'],
    ['https://www.rottentomatoes.com/m/matrix', 'rt:matrix'],
    ['https://letterboxd.com/film/the-matrix/', 'letterboxd:the-matrix'],
    ['https://www.metacritic.com/movie/the-matrix', 'metacritic:the-matrix'],
    ['https://www.imdb.com/name/nm0000206/', null],
    ['https://example.com/movie/603', null],
  ];

  for (const [input, expected] of cases) {
    test(`reads ${JSON.stringify(input)}`, () => {
      expect(parseRef(input)).toBe(expected);
    });
  }
});
