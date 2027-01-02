/* global module */
// Helpers the admin pages share: the text they build their rows with, and the answers they read.

// `s` as text safe to place in HTML markup or a double-quoted attribute: the admin pages build rows as markup strings.
function escapeHtml(s) {
  return String(s).replace(/[&<>"]/g, function (c) {
    return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c];
  });
}

// A span of `ms` as its two largest units ("2h 5m", "7m", "42s"); `secondsInTheHour` keeps the seconds
// of a span under an hour ("7m 12s").
function ageText(ms, secondsInTheHour) {
  if (ms < 0) ms = 0;
  var s = Math.floor(ms / 1000);
  if (s < 60) return s + 's';
  var m = Math.floor(s / 60);
  if (m < 60) return secondsInTheHour ? m + 'm ' + (s % 60) + 's' : m + 'm';
  var h = Math.floor(m / 60);
  return h + 'h ' + (m % 60) + 'm';
}

// A fetch response's JSON as `decode` reads it, or an "HTTP <status>" error for a refusal.
async function jsonOrThrow(r, decode) {
  if (!r.ok) throw new Error('HTTP ' + r.status);
  return decode(await r.json());
}

/** The fields of a listing key a line ends with, by name: a venue page's key (venue, page, title) or a published
 *  one's (venue, title, year, directors). The resolver's last explanation line names its cluster's first listing so
 *  (`node Native(venue,page,title)`, the key's case-class text), and the documents hold it as text. */
function keyFields(text) {
  var at = text.search(/(Native|Published)\(.*\)$/);
  if (at < 0) return null;
  var kind = text.slice(at).match(/^(Native|Published)/)[1], inner = text.slice(at + kind.length + 1, -1);
  var fields = kind === "Native" ? nativeKeyFields(inner) : publishedKeyFields(inner);
  return fields && { at: at, fields: fields };
}
function nativeKeyFields(inner) {
  var m = inner.match(/^(.*?),((?:https?:\/\/)[^,]*),(.*)$/) || inner.match(/^([^,]*),([^,]*),(.*)$/);
  return m && [["venue", m[1]], [/^https?:/.test(m[2]) ? "page" : "id", m[2]], ["title", m[3]]];
}
function publishedKeyFields(inner) {
  var m = inner.match(/^(.*?),(.*),(?:Some\((\d+)\)|None),\w*\((.*)\)$/);
  return m && [["venue", m[1]], ["title", m[2]]].concat(m[3] ? [["year", m[3]]] : [], m[4] ? [["directors", m[4]]] : []);
}
function tmdbUrl(id) { return "https://www.themoviedb.org/movie/" + id; }
/** The page a question asks (`family|kind|subject`): a record's own page — the ratings sites' pages, IMDb's, the
 *  Wikidata item —, a title's search on that site, the poster itself; null where none is known. */
function answerUrl(text) {
  var parts = text.split("|"), family = parts[0], kind = parts[1], subject = parts.slice(2).join("|"), q = encodeURIComponent(subject);
  if (!subject) return null;
  var records = {
    imdb: "https://www.imdb.com/title/" + subject + "/", filmweb: "https://www.filmweb.pl/Film?id=" + subject,
    rt: "https://www.rottentomatoes.com/m/" + subject, metacritic: "https://www.metacritic.com/movie/" + subject + "/",
    wiki: "https://www.wikidata.org/wiki/" + subject, tmdb: tmdbUrl(subject)
  };
  var searches = {
    imdb: "https://www.imdb.com/find/?s=tt&q=" + q, filmweb: "https://www.filmweb.pl/search#/film?query=" + q,
    rt: "https://www.rottentomatoes.com/search?search=" + q, metacritic: "https://www.metacritic.com/search/" + q + "/?category=2",
    wiki: "https://www.wikidata.org/w/index.php?search=" + q, tmdb: "https://www.themoviedb.org/search/movie?query=" + q
  };
  if (/^https?:\/\//.test(subject)) return subject;
  if (kind === "record") return records[family] || null;
  if (kind === "title") return searches[family] || null;
  return null;
}

// The CommonJS export is inert in a browser: the pages read these as globals, their tests through it.
if (typeof module !== 'undefined' && module.exports) module.exports = { escapeHtml, ageText, jsonOrThrow, tmdbUrl, answerUrl, keyFields };
