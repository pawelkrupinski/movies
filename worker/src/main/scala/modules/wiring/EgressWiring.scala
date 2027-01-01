package modules.wiring

import services.cinemas.common.ZyteFallback
import services.cinemas.pl.MultikinoClient
import services.cinemas.uk.{VistaAuthHarvester, VistaChain}
import services.metrics.worker.PaidEgressMetrics
import tools.{HttpFetch, HttpOutcomeRecorder, ProxyChain, ProxyProbe, ResidentialProxy, ResidentialProxyProbe, ResidentialShards, StickyShardHttpFetch}

/** Cinema-site egress routes: the residential-proxy chains the Cloudflare-blocked
 *  venues scrape through (plus the one Zyte route for a venue the proxy cannot
 *  reach), each a seam the fixture wirings collapse back onto `httpFetch`. */
trait EgressWiring { self: WorkerWiring =>
  import EgressWiring.ResidentialProxyService

  // Residential-proxy egress (Decodo static-ISP, PL Netia) for the cinema sites
  // that Cloudflare-block our Fly datacenter IP. Non-secret host+ports come from
  // the committed residential-proxy.properties; the DECODO_PROXY_USER/PASS secrets
  // come from Env (the process environment). Set only when both are present — absent in
  // local/test, where the chain collapses to the direct path. See the
  // `reference_decodo_isp_proxy` memory.
  // One RealHttpFetch per Decodo pool IP (each pinned, own cookie jar), built
  // once and shared by the proxied clients; None where the DECODO_PROXY_* secrets
  // aren't set (local/CI/fixture-replay → direct). Sharing the shards means
  // each IP warms its Multikino session at most once and reuses it across the
  // venues routed there.
  private lazy val proxyShards: Option[IndexedSeq[HttpFetch]] = residentialProxyShards

  /** Where [[proxyShards]] comes from — a seam so the test wirings can refuse the proxy
   *  whatever environment they are handed: `TestWiring` answers None. */
  protected def residentialProxyShards: Option[IndexedSeq[HttpFetch]] =
    ResidentialShards.fromCredentials(configuration.proxyUser, configuration.proxyPassword, tlsContext)

  /** The residential proxy's health check — a CONNECT through each pool port — that a venue failing on the proxy is
   *  parked on and released by (`ProxyParking`); None where the proxy isn't configured. A seam like
   *  [[residentialProxyShards]]: `TestWiring` answers None. */
  protected def residentialProxyProbe: Option[ProxyProbe] =
    ResidentialProxy.fromCredentials(configuration.proxyUser, configuration.proxyPassword).map(new ResidentialProxyProbe(_))

  // Proxy primary → `fallback` (direct), so a proxy IP that's ever unreachable/burned
  // rolls over to the direct fetch rather than failing outright. There is no paid
  // leg behind the proxy any more: Zyte was dropped as its fallback on 2026-10-05.
  //
  // StickyShardHttpFetch fans each client's venues across all the pool IPs, keyed
  // by venue URL so a given venue always egresses via the same IP while different
  // venues spread across the pool. This keeps Multikino off a single pinned IP —
  // notably it avoids getting stuck on `ports.head`, which is a M247 *datacenter*
  // IP that Multikino's Cloudflare blocks — and lets each IP hold its own warmed
  // Multikino session. (It is NOT what cleared the 2026-06-16 "Limit: 3" outage:
  // that was a Decodo auth rejection — the worker's egress IP fell off the
  // whitelist on a machine recreate — fixed account-side, not in this code.)
  //
  // `warmUrl` wraps EACH shard in its own SessionWarmingHttpFetch — for Multikino,
  // whose films API 401s on a cold call from the proxy IP until the homepage warms
  // a session cookie (verified 2026-06-16). Per-venue stickiness means the warm
  // and the API retry share an IP, and each IP warms once then reuses the cookie.
  // Stateless venues (biletyna, ck105) pass None.
  //
  // `keyOf` chooses the sticky-shard key. The default (host+path) spreads venues
  // across IPs — right for stateless per-venue scrapes (flicks, Cineworld). Vue
  // needs HOST-only stickiness instead: its token cookie is minted by a POST to
  // `/auth/token` and spent by a GET to `/…/films` — different PATHS — so host+path
  // would split them onto different IPs and lose the cookie. Host-only funnels all
  // of a brand's traffic onto one IP+cookie jar; fine at Vue's ~88-venue/420-min
  // volume, well under Decodo's concurrent-auth cap.
  //
  // The proxy leg is circuit-broken (ProxyMeters.breakerGuarded), unlike every
  // other leg of this chain: it is the only one built from raw RealHttpFetch
  // shards with none of HttpWiring's protective wrapping (no
  // HostCircuitBreakerHttpFetch, no per-host pacing). Without it, a Decodo
  // account-wide outage (every tunnel 503ing, 2026-09-10) makes EVERY venue call
  // pay the full connect/request timeout on a dead tunnel before FallbackHttpFetch
  // even tries the next leg — with only 4 worker threads, that alone starved
  // throughput across every task type sharing the pool, not just the proxied
  // scrapers, and surfaced as `Worker task queue head-of-line age high` (UK
  // climbed past 2600s). The breaker opens per destination host after a few
  // consecutive tunnel failures and fast-fails (~0ms) for the cooldown, so the
  // chain falls through to `fallback` almost immediately instead of queuing
  // behind a doomed proxy attempt on every single call.
  private def proxyPrimary(fallback: HttpFetch, warmUrl: Option[String] = None,
                           keyOf: String => String = StickyShardHttpFetch.hostAndPath): HttpFetch =
    proxyShards.fold(fallback)(shards => ProxyChain.proxyPrimary(ProxyChain.warmed(shards, warmUrl), fallback, clock, stopwatch, keyOf,
      tools.ProxyMeters(decodoMeter, decodoBreakerMeter, recordProxyOutcome)))

  // Meter the residential-proxy leg to /uptime: a green "Residential proxy" bar
  // means the proxy served, a red one means it failed and we fell back to direct
  // (which, for a Cloudflare-blocked origin, usually fails too). Aggregated across
  // all proxied cinemas into one row. Only the "proxy" leg is metered.
  private def recordProxyOutcome(backend: String, error: Option[String]): Unit =
    if backend == "proxy" then error match {
      case None        => uptimeMonitor.recordSuccess(ResidentialProxyService)
      case Some(label) => uptimeMonitor.recordFailure(ResidentialProxyService, label)
    }

  // Each paid leg's per-request outcome, for `PaidEgressFailing` (see PaidEgressMetrics).
  private lazy val zyteMeter: HttpOutcomeRecorder =
    workerMetrics.paidEgress.recorderFor(country.code, PaidEgressMetrics.Provider.Zyte)
  private lazy val decodoMeter: HttpOutcomeRecorder =
    workerMetrics.paidEgress.recorderFor(country.code, PaidEgressMetrics.Provider.Decodo)
  private lazy val decodoBreakerMeter: tools.CircuitBreakerMeter =
    workerMetrics.httpBreakers.meterFor(country.code, services.metrics.worker.HttpBreakerMetrics.Leg.Decodo)

  // The one fetch the Zyte route below calls the Zyte API through: a bare leaf (no proxy, no retry above it, which would
  // pay for each repeat of a POST). Lazy, and handed on by name, so a wiring without ZYTE_API_KEY never builds it.
  lazy val zyteApiFetch: HttpFetch = new tools.RealHttpFetch(tls = tlsContext)

  /** The key the paid Zyte uses below are built with — None means this wiring has no
   *  Zyte leg anywhere (`zyteFetch` collapses to direct, the Odeon harvester mints no
   *  token). A seam so the test wirings can refuse Zyte whatever environment they are
   *  handed: `TestWiring` answers None. */
  protected def zyteApiKey: Option[settings.ZyteApiKey] = configuration.zyteApiKey

  lazy val multikinoFetch: HttpFetch = proxyPrimary(httpFetch, warmUrl = Some(MultikinoClient.HomeUrl))
  // The same route for Multikino's share-card POSTERS, but NOT metered to the "Residential proxy"
  // /uptime row: that row says how often the SCRAPES fall off the proxy, and a poster the origin
  // refuses through the proxy is not the proxy failing. Its own breaker too, so poster failures
  // never open the scrapes'. The paid-egress counters still see it: it is paid for.
  lazy val multikinoPosterFetch: HttpFetch =
    proxyShards.fold(httpFetch)(shards => ProxyChain.proxyPrimary(ProxyChain.warmed(shards, Some(MultikinoClient.HomeUrl)), httpFetch,
      clock, stopwatch, meters = tools.ProxyMeters(decodoMeter, decodoBreakerMeter)))
  // Zyte residential egress → direct fallback (Zyte only when ZYTE_API_KEY is set), for
  // the one venue whose origin blocks the Decodo proxy too (see CinemaScraperCatalog).
  // Never a fallback behind the proxy — see feedback_zyte_is_decodo_fallback_only.
  lazy val zyteFetch: HttpFetch = ZyteFallback.fetchFor(httpFetch, zyteApiFetch, zyteApiKey, stopwatch, zyteMeter)
  // biletyna.pl 403s our datacenter IP; residential proxy primary, direct fallback.
  lazy val biletynaFetch: HttpFetch = proxyPrimary(httpFetch)
  // www.flicks.co.uk 403s our datacenter IP behind Cloudflare (verified 2026-07-26
  // from kinowo-worker-uk: the identical GET returns 403 from Fly, 200 from a
  // residential IP; every Decodo pool IP returns 200 too). Flicks is the ONLY UK
  // source (and, via flicksUs, the AMC/Regal/Malco fallback for the US), so the
  // block took all ~843 UK venues red at once. Residential proxy primary. The direct
  // fallback is NOT blocked from the Hetzner k3s egress that replaced Fly: a sessions
  // page (`/cinema/sessions/dominion-edinburgh/2026-11-22/`) answered 200 with its
  // listing, no challenge, from k3s-worker-1 on 2026-11-12, so a Decodo-side outage
  // rolls these venues onto a working direct path.
  lazy val flicksFetch: HttpFetch = proxyPrimary(httpFetch)

  // Vue/CinemaxX films API is Cloudflare-403'd from our Fly IP (like flicks) AND
  // token-gated, so it egresses residential AND host-sticky (one IP+cookie for the
  // token POST + films GET — see proxyPrimary/keyOf) and falls back to direct if
  // the proxy is down. Cineworld reuses flicksFetch (GET-only, no cookie, so
  // per-venue stickiness is fine). Showcase/Everyman still reach their origins directly.
  lazy val vueFetch: HttpFetch = proxyPrimary(httpFetch, keyOf = StickyShardHttpFetch.hostOnly)

  // vwc.odeon.co.uk — Odeon's Vista ocapi backend — is Cloudflare-403'd too. It was
  // NOT when the client was written: it answered our Fly egress directly, and only
  // the www page needed a browser. The 2026-08-29 move to Hetzner changed the egress
  // IP and the identical GET now returns 403 (a Cloudflare "Attention Required" page)
  // from k3s-worker-1 while returning 401 — i.e. reaching the origin, just
  // unauthenticated — from a residential IP and from every Decodo pool port. That
  // took all 102 Odeon venues red at once, so the data fetch moves onto the proxy.
  // Per-venue (default host+path) stickiness, not host-only: Odeon carries its auth
  // in a header, not a cookie, so nothing has to share an IP, and the per-date
  // showtimes paths spread the sweep across the pool.
  // The proxy ALONE, no direct leg behind it: k3s-worker-1's own IP is still refused
  // (403, re-checked 2026-11-12), so the direct leg only ever added a Cloudflare 403 to
  // each Decodo failure: 459 of the 461 Odeon 403s of 2026-10-29..11-12, every one
  // behind a proxy-side 503 / tunnel 502 / connect timeout.
  lazy val odeonFetch: HttpFetch =
    proxyShards.fold(httpFetch)(ProxyChain.proxyAlone(_, clock, stopwatch,
      meters = tools.ProxyMeters(decodoMeter, decodoBreakerMeter, recordProxyOutcome)))
  // Odeon's POSTERS (vwc.odeon.co.uk/CDN, refused to the worker's IP like the data): the
  // same proxy-only route, but on a breaker of its own and off the "Residential proxy"
  // /uptime row, as Multikino's posters are — a poster the CDN fails must not open the
  // breaker every Odeon scrape goes through, nor read as the proxy failing.
  lazy val odeonPosterFetch: HttpFetch =
    proxyShards.fold(httpFetch)(ProxyChain.proxyAlone(_, clock, stopwatch, meters = tools.ProxyMeters(decodoMeter, decodoBreakerMeter)))

  // Harvests Odeon's ~12h Vista JWT via Zyte browserHtml (the estate-wide token
  // lives in the Cloudflare-gated www page; the ocapi DATA host is open). Lazy TTL
  // cache — ~2 browser fetches/day — so Odeon's ocapi pulls run over plain `http`.
  // No key (CI/local) → token() is None → Odeon venues ride the flicks fallback.
  lazy val odeonAuthHarvester: VistaAuthHarvester = vistaHarvester(VistaChain.Odeon)
  // Curzon's own ~12h Vista JWT, harvested the same way from curzon.com (one Zyte browserHtml ~2x/day); its ocapi
  // rides the same residential proxy route (`odeonFetch`, Cloudflare on `digital-api.curzon.com` too).
  lazy val curzonAuthHarvester: VistaAuthHarvester = vistaHarvester(VistaChain.Curzon)

  private def vistaHarvester(chain: VistaChain): VistaAuthHarvester =
    new VistaAuthHarvester(chain, () => VistaAuthHarvester.zyteFetchPage(zyteApiFetch, zyteApiKey, chain, meter = zyteMeter), now = () => clock.millis())
}

object EgressWiring {
  /** The /uptime row the residential-proxy leg is metered under. */
  private val ResidentialProxyService = "Residential proxy"
}
