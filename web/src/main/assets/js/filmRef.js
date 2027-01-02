// A pasted link or id as the server's FilmRef.parse reads it — a preview for the
// /debug/review "own answer" box only; the server decides. Pure: the page and
// its tests read the same function (the CommonJS export is inert in a browser).
/* global module */
(function (root) {
  const POSITIVE_INTEGER = /^\d+$/;
  const IMDB_ID = /^tt\d{5,}$/;
  const WIKIDATA_ID = /^Q\d+$/;

  const withoutLeadingZeros = (id) => id.replace(/^0+(?=\d)/, '');

  // `source:id` forms: the id's check and how the server spells the reference.
  const SOURCE_FORMS = {
    tmdb: (id) => (POSITIVE_INTEGER.test(id) ? 'tmdb:' + parseInt(id, 10) : null),
    imdb: (id) => (IMDB_ID.test(id) ? 'imdb:' + id : null),
    wikidata: (id) => (WIKIDATA_ID.test(id) ? 'wikidata:' + id : null),
    filmweb: (id) => (POSITIVE_INTEGER.test(id) ? 'filmweb:' + withoutLeadingZeros(id) : null),
    rt: (id) => 'rt:' + id,
    letterboxd: (id) => 'letterboxd:' + id,
    metacritic: (id) => 'metacritic:' + id,
  };

  function fromSourceId(text) {
    const colon = text.indexOf(':');
    if (colon < 0) return null;
    const source = text.slice(0, colon).toLowerCase();
    const id = text.slice(colon + 1).trim();
    const known = Object.prototype.hasOwnProperty.call(SOURCE_FORMS, source);
    return known && id ? SOURCE_FORMS[source](id) : null;
  }

  // Each site: its domain, the path segments that precede the id (the first present wins),
  // what the segment after must match, and the reference it spells.
  const SITES = [
    ['themoviedb.org', ['movie'], /^(\d+)/, (m) => 'tmdb:' + parseInt(m[1], 10)],
    ['imdb.com', ['title'], /^(tt\d{5,})$/, (m) => 'imdb:' + m[1]],
    ['filmweb.pl', ['film'], /-(\d+)$/, (m) => 'filmweb:' + m[1]],
    ['wikidata.org', ['wiki', 'entity'], /^(Q\d+)$/, (m) => 'wikidata:' + m[1]],
    ['rottentomatoes.com', ['m'], /^(.+)$/, (m) => 'rt:' + m[1]],
    ['letterboxd.com', ['film'], /^(.+)$/, (m) => 'letterboxd:' + m[1]],
    ['metacritic.com', ['movie'], /^(.+)$/, (m) => 'metacritic:' + m[1]],
  ];

  function fromUrl(text) {
    const address = text.indexOf('://') >= 0 ? text : 'https://' + text;
    if (!URL.canParse(address)) return null;
    const url = new URL(address);
    const host = url.hostname.toLowerCase().replace(/^www\./, '').replace(/^m\./, '');
    const segments = url.pathname.split('/').filter(Boolean);
    const after = (marker) => {
      const at = segments.indexOf(marker);
      return at >= 0 && at + 1 < segments.length ? segments[at + 1] : null;
    };
    const site = SITES.find(([domain]) => host.slice(-domain.length) === domain);
    if (!site) return null;
    const [, markers, pattern, spell] = site;
    const id = markers.map(after).find(Boolean);
    const found = id && pattern.exec(id);
    return found ? spell(found) : null;
  }

  function parseRef(input) {
    const text = String(input || '').trim();
    if (!text) return null;
    if (IMDB_ID.test(text)) return 'imdb:' + text;
    if (WIKIDATA_ID.test(text)) return 'wikidata:' + text;
    if (POSITIVE_INTEGER.test(text)) return 'tmdb:' + parseInt(text, 10);
    if (text.indexOf('://') >= 0 || /^(www\.)?[a-z0-9.-]+\.[a-z]{2,}\/.*/.test(text)) return fromUrl(text);
    return fromSourceId(text);
  }

  const api = { parseRef };
  if (typeof module !== 'undefined' && module.exports) module.exports = api;
  if (root) root.FilmRef = api;
})(typeof window !== 'undefined' ? window : null);
