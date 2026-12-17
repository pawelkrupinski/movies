// The page's one door to the network: a request that may give up after a time, the beacon that outlives the page and
// the server-sent event stream.

/* exported openEventStream, sendBeaconJson, sendRequest */

// `fetch`, abandoned after `timeoutMs` when one is given (a request that hangs would otherwise hold whatever waits on it).
function sendRequest(url, init, timeoutMs) {
  if (!timeoutMs) return fetch(url, init);
  const abort = new AbortController();
  const giveUp = setTimeout(() => abort.abort(), timeoutMs);
  return fetch(url, { ...init, signal: abort.signal }).finally(() => clearTimeout(giveUp));
}

// `body` (a JSON string) posted so that it survives the page going away: a beacon, or a keepalive request without one.
function sendBeaconJson(url, body) {
  if (navigator.sendBeacon) navigator.sendBeacon(url, new Blob([body], { type: 'application/json' }));
  else fetch(url, { method: 'POST', body: body, headers: { 'Content-Type': 'application/json' }, keepalive: true });
}

// The server-sent event stream at `url`, which the browser reconnects by itself when the connection drops.
function openEventStream(url) {
  return new EventSource(url);
}
