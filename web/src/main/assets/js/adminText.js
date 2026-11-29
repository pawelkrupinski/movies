// Text helpers the admin pages build their rows with.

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
