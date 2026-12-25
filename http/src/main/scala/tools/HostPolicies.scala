package tools

import java.net.http.HttpClient
import java.time.Duration

/** The per-host network policy [[RealHttpFetch]] consults — the ONE place a host
 *  earns a non-default connect/request timeout, an outbound pace, an
 *  identifying header, or HTTP/2. A host that needs any of those gets ONE row in [[all]]
 *  — no bespoke predicate, constant, or if-branch per host. The lookups below
 *  all read that one table (first matching row wins). Add a host = append a
 *  row; nothing else changes.
 *
 *  Rows match by host SUFFIX, so a sibling market on a different host (a new
 *  Flicks or Webedia ccTLD) gets NOTHING from its sibling's row — it is unpaced
 *  until it earns its own.
 *
 *  This is a plain `object`, initialised in declaration order on first touch:
 *  the defaults come before the table that reads them, and `RealHttpFetch`'s
 *  eager per-instance client build reads [[all]] — so the whole table exists
 *  before any client does. Keep every member a strict `val`; a lazy row could
 *  reorder that. */
object HostPolicies {
  private val ReadTimeoutDurationofSeconds4 = Duration.ofSeconds(4)
  private val ReadTimeoutDurationofSeconds15 = Duration.ofSeconds(15)
  private val ReadTimeoutDurationofSeconds10 = Duration.ofSeconds(10)
  private val ReadTimeoutDurationofSeconds40 = Duration.ofSeconds(40)
  private val ReadTimeoutDurationofMinutes3 = Duration.ofMinutes(3)
  private val Every1400Millis = Duration.ofMillis(1400)
  private val Every1000Millis = Duration.ofMillis(1000)
  private val Every500Millis = Duration.ofMillis(500)
  private val Every200Millis = Duration.ofMillis(200)
  private val ReadTimeoutDurationofSeconds8 = Duration.ofSeconds(8)

  /** The tight default connect budget: a live host's TCP+TLS handshake finishes
   *  in well under a second, so 5s frees a stalled fan-out slot fast. See the
   *  comment on RealHttpFetch's client builder for why low matters. */
  val DefaultConnectTimeout: Duration = Duration.ofSeconds(5)

  /** The default per-request (response-read) budget: a slow-but-alive upstream
   *  legitimately needs longer than the connect phase, so this stays generous. */
  val DefaultRequestTimeout: Duration = Duration.ofSeconds(30)

  /** HTTP/1.1 unless a row opts in. HTTP/2 multiplexes a concurrent burst onto one warm
   *  connection — measured 2026-10-23 from the laptop, 5 concurrent GETs on a warm client:
   *  HTTP/1.1 opened 4 more TLS connections, HTTP/2 none, and finished 2-4x sooner on the
   *  low-latency hosts (filmweb 141-310ms → 43ms, helios 400-455 → 160-190ms, IMDb
   *  suggestions 150-190 → 45-66ms); sequential fetches are a wash (keep-alive reuses the
   *  connection either way). It stays opt-in because Cloudflare fingerprints the JDK's
   *  HTTP/2 SETTINGS frame — a naive h2 probe of Metacritic was challenged where our
   *  HTTP/1.1 shape is served — and most cinema origins (several behind Cloudflare,
   *  reached through the Decodo tunnel, which carries h2 end to end) are paced or serial,
   *  where multiplexing buys nothing. */
  val DefaultHttpVersion: HttpClient.Version = HttpClient.Version.HTTP_1_1

  /** The browser string kinoprogramm.com accepts — see its row below. */
  val KinoprogrammUserAgent: String =
    "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/126.0.0.0 Safari/537.36"

  /** Ocine's ticketing servers, one a venue (`tickets.ocine<venue>.es`): the hosts its row in [[all]] paces. */
  private val OcineHosts: Set[String] =
    Set("arenys", "blanes", "copo", "gavarres", "girona", "granollers", "magic", "mendibil",
      "platjadaro", "plazaeboli", "premium7palmas", "premiumaqua", "premiumbahiareal",
      "premiumestepark", "premiumgranvia", "premiumlleida", "premiumlosfresnos",
      "premiumportopi", "quadernillos", "rioshopping", "roquetes", "serrallo",
      "urbancaleido", "urbanxmadrid", "vendrell", "vilaseca")
      .map(venue => s"tickets.ocine$venue.es")

  /** The per-host policy table — the single place a host earns a non-default
   *  timeout, pace, header, or HTTP version. First matching row wins. */
  val all: Seq[HostPolicy] = Seq(
    // Helios's REST API (restapi.helios.pl) — both the screening/event LIST that
    // HeliosClient fetches per cinema AND the per-screen/detail enrichment. On
    // 2026-07-05 the host degraded to answering in ~5-7s: UNDER the old 8s budget,
    // so calls SUCCEEDED (slow) instead of timing out — the HostCircuitBreaker only
    // trips on timeouts/5xx, so it never opened, and ~30 Helios venues each holding
    // a fetch ~5-7s pinned the worker's CPU and drained shared-cpu credit to the
    // floor for hours. 4s is above the ~1-3s a healthy call takes but BELOW the slow
    // tail, so a degraded host now TIMES OUT → the breaker opens → Helios is skipped
    // for the cooldown (it degrades to its NUXT repertoire; detail only enriches).
    // HTTP/2: ~30 venues' list + detail calls land on this one nginx origin at once, and
    // a warm h2 connection carries a 5-request burst in ~170ms vs ~430ms over HTTP/1.1.
    HostPolicy(Set("restapi.helios.pl"), requestTimeout = ReadTimeoutDurationofSeconds4, httpVersion = HttpClient.Version.HTTP_2),

    // Filmweb (Varnish, no Cloudflare) and IMDb's suggestion CDN (CloudFront, `findId`):
    // fetched concurrently by enrichment and identity lookups, where a warm h2 connection
    // carries a 5-request burst ~3x sooner and with no extra TLS handshakes (see
    // DefaultHttpVersion).
    HostPolicy(Set("filmweb.pl", "v3.sg.media-imdb.com"), httpVersion = HttpClient.Version.HTTP_2),

    // Metacritic's slow Cloudflare-fronted origin. It answers our datacenter
    // egress in ~1-6s on a good day (≈35% of metascore fetches legitimately take
    // >5s, so the 8s budget above would cut them), but a Cloudflare challenge or
    // hang can stretch a page past the 30s default and pin a rating-refresh slot.
    // 15s frees the slot ~2× sooner while clearing the healthy tail; metascore
    // enrichment is best-effort, retried next cycle, so an occasional cut is free.
    HostPolicy(Set("metacritic.com"), requestTimeout = ReadTimeoutDurationofSeconds15),

    // Kino Muza (Poznań). Its pages answer in ~1-3s (homepage and /movie/<slug>/, 2026-11-12),
    // but from 2026-11-07 a detail page would sometimes hang the full 30s default, three
    // attempts in a row (~1,250 lines in five days): 90s held per page, and four of them
    // before the breaker opened. 10s clears the healthy tail threefold and trips it 3x sooner.
    HostPolicy(Set("kinomuza.pl"), requestTimeout = ReadTimeoutDurationofSeconds10),

    // Kino Iluzjon (Filmoteka Narodowa). Its TLS handshake is pathologically slow
    // — the TCP connect lands instantly but the handshake itself takes 20-30s (the
    // server's own latency, reproducible with openssl, not our cert path). Under
    // the 5s default connect budget every fetch died with HttpConnectTimeout-
    // Exception, leaving it perpetually red on /uptime though the page returns 200
    // given time. 40s covers the handshake; the read budget stays the default.
    HostPolicy(Set("iluzjon.fn.org.pl"), connectTimeout = ReadTimeoutDurationofSeconds40),

    // Zyte's extract API retries a hard upstream inside one call, so a slow answer is normal: 3 minutes. The bound still
    // matters: an API that accepted the connection and never answered once parked the calling scrape thread for ever.
    HostPolicy(Set("api.zyte.com"), requestTimeout = ReadTimeoutDurationofMinutes3),

    // IMDb's GraphQL CDN — the endpoint every IMDb rating and the whole
    // SourceData(Imdb) slot (director, cast, runtime, poster) comes from. On
    // 2026-08-01 its edge began 403-ing any request that doesn't name a client:
    // an nginx "403 Forbidden" HTML page, so the block is at the CDN, before the
    // API. Nothing about us changed and it is not an IP ban — a residential IP is
    // refused identically, and the Fly egress is served identically once the
    // header is present. The symptom was silent: `ImdbClient.lookup` swallows the
    // throw into `None`, so every film in all three countries logged "rating none"
    // while the ratings simply stopped refreshing. `imdb-web-next` is the name
    // imdb.com's own front-end sends. The suggestion host (v3.sg.media-imdb.com,
    // used by `findId`) is a different origin and is NOT blocked — no row for it.
    HostPolicy(
      Set("caching.graphql.imdb.com"),
      headers = Map("x-imdb-client-name" -> "imdb-web-next"),
    ),

    // kinomalta.pl (Kino Malta Charlie Monroe) answers some requests, our Chrome/124 GET among them, with a 519-byte
    // 200 page marked `efeb-uacheck`: a script that sets the cookie `efeb_js=1` and reloads. The same request with that
    // cookie gets the listing, from the laptop and from k3s-worker-1 alike (2026-12-24): a request-shape rule, not an
    // IP block. Most likely the "decoy page" of 2026-12-11 and 12-12 too; without the cookie the venue sat on the
    // Filmweb fallback from 2026-12-21.
    HostPolicy(
      Set("kinomalta.pl"),
      headers = Map("Cookie" -> "efeb_js=1"),
    ),

    // Filmstarts (Webedia DE). Germany's 1,515 venues each fan out one listing
    // fetch plus one request per advertised day onto ONE origin, and with no
    // pacing the worker's fan-out delivers them in bursts the host answers with
    // 429. That was our steady state, not an anomaly: ThrottledHttpFetch's
    // reactive 5s gate then parked the venue past AdaptiveTimeoutScraper's
    // budget, so the scrape was cut and DE went stale. 250ms (~4 req/s) was that
    // starting pace, and the 429s never stopped: one live worker.log carried
    // 3,118 of them, and 429 was the ONLY HTTP status in it — no 403s, no 5xx,
    // so this is purely self-inflicted, not a Fly-ASN block.
    // The cost is worse than the lost request: a 429 trips
    // HostCircuitBreakerHttpFetch, whose 60s open window fast-fails all of a
    // venue's day requests at once ("all 7 showtime requests ... failed"), and
    // RetryWithBackoff then re-runs the whole cinema up to 3x. So the fast pace
    // spent its budget three times over on requests that could never land, and
    // only ~30% of scrapes were succeeding.
    // The pace-report logging (see ThrottledHttpFetch, surfaced at INFO in the
    // worker's logback-base.xml) turned that search into measurement. 500ms was
    // 100% clean overnight but only ~95% under German morning load — a steady
    // ~4-5% throttle with bursts to ~35%. 1000ms (~1 req/s) looked clean at the
    // time, but panel-14 of kinowo-worker-diag over 2026-07-27/28 showed it was
    // not: a metronome-flat 60 req/min for ~15min, then 4 consecutive 429s, then
    // a ~5min DE-wide scrape blackout, on a ~20min cycle. The blackout is the
    // breaker doing its job — during it we sent 1-4 req/min and Filmstarts 429'd
    // EVERY one, so it blocks us outright for minutes once tripped — but it cost
    // ~25% of DE's scrape wall-clock and 9,648 rescheduled ScrapeChunk tasks a
    // day. 1 req/s simply sits above what Filmstarts tolerates sustained: the
    // long-run rate we actually got through, blackouts included, was ~45 req/min.
    // 1400ms (~43 req/min) drops just under that ceiling for 0 throttled.
    // The cost is the sweep, but less than the old ×7 arithmetic suggested: the
    // client reads `data-showtimes-dates` and fetches only ADVERTISED days
    // (production counters: 51,973 day-chunks over 14,862 venue sweeps = ~3.5
    // days/venue), so a sweep is ~6.9k requests, not 10.7k — ~161min at 1400ms,
    // still inside DE's cadence (its k3s overlay), which therefore does
    // NOT move with this. Pace and cadence stay coupled all the same — pace sets
    // sweep length, cadence sets the budget, and WorkerScrapeCadenceConfigSpec
    // asserts sweep ≤ cadence so neither can drift alone.
    // KINOWO_FILMSTARTS_PACE_MS still overrides this live (per request) for
    // re-tuning without a redeploy.
    HostPolicy(
      Set("filmstarts.de"),
      minRequestInterval = Some(Every1400Millis),
      paceKnob           = Some(PaceKnob.Filmstarts),
    ),

    // kinoprogramm.com — Germany's FALLBACK behind Filmstarts (KinoprogrammClient),
    // fetched only for venues whose Filmstarts scrape keeps failing, so it is idle
    // until Filmstarts has trouble — and then, in a whole-site outage, all 1,515
    // venues fall back at once at ~5 week-pages each. 1s keeps that burst to ~2h
    // per sweep, inside DE's 10h cadence, at the rate probing ran without a 429.
    //
    // Its User-Agent is pinned because the site refuses SOME browser strings
    // outright — HTTP 403 for Chrome/124.0.0.0 (our default) and Chrome/131.0.0.0,
    // 200 for Chrome/126.0.0.0 and 140.0.0.0, deterministically (2026-09-26), a
    // blocklist of UA strings rather than a rate limit. If this one starts 403ing
    // too, that is the first thing to check.
    HostPolicy(
      Set("kinoprogramm.com"),
      minRequestInterval = Some(Every1000Millis),
      paceKnob           = Some(PaceKnob.Kinoprogramm),
      headers            = Map("User-Agent" -> HostPolicies.KinoprogrammUserAgent),
    ),

    // kinoheld.de's GraphQL API — the primary source for the German venues Filmstarts
    // does not list (KinoheldClient), one POST per 100 shows: ~2 per venue, five for a
    // multiplex. Harvesting all 2,159 venues at 5 concurrent requests drew no 429
    // (2026-10-11), and nobody publishes a limit, so 500ms is a courtesy that still
    // sweeps the few hundred kinoheld venues in minutes. Retunable live.
    HostPolicy(
      Set("kinoheld.de"),
      minRequestInterval = Some(Every500Millis),
      paceKnob           = Some(PaceKnob.Kinoheld),
    ),

    // Cineamo's public JSON API (CineamoClient) — German venues' showings, ten a page,
    // so a multiplex is ~15 GETs and a sweep of every venue it serves thousands. 6
    // concurrent readers drew no 429 over ~9k requests (2026-10-11); nobody publishes a
    // limit, so 200ms is a courtesy that still sweeps it well inside DE's cadence.
    HostPolicy(
      Set("api.cineamo.com"),
      minRequestInterval = Some(Every200Millis),
      paceKnob           = Some(PaceKnob.Cineamo),
    ),

    // SensaCine (Webedia ES). Spain's 594 venues reach the SAME client Germany
    // does on a DIFFERENT host, and that difference is the whole reason this row
    // exists: `HostPolicies` rows match by host SUFFIX, so `filmstarts.de` does
    // NOT match `www.sensacine.com` and a market without its own row is not paced
    // AT ALL. That is the exact condition that produced the UK's self-inflicted
    // 429 storm, and it would be worse here because the two markets look
    // identical in the code — one client, one parser, one set of dashboards.
    //
    // 1400ms is Filmstarts' number, adopted deliberately rather than measured:
    // same vendor, same platform, same request shape, and Germany spent three
    // separate retunes (250 -> 500 -> 1000 -> 1400ms) discovering that anything
    // faster sits above what a Webedia origin tolerates sustained. Starting a
    // sibling market at the pace its sibling converged on costs Spain some sweep
    // length and risks nothing; starting it fast would rediscover the same
    // blackout-and-breaker cycle on a second country.
    //
    // It is only a STARTING point, and it is cheap to move: a Spanish venue
    // advertises far fewer days than a German one (measured 2026-09-01 over 30
    // venues: mean 7.8 requests per venue including its listing fetch, max 19,
    // against Germany's 13.4), so the sweep is 594 x 12 x 1400ms = ~2.8h inside a
    // 420min cadence — a ~40% duty cycle, well clear of the 100% the UK tried and
    // reverted. If Spain proves to tolerate more, KINOWO_SENSACINE_PACE_MS retunes
    // it live, and WorkerScrapeCadenceConfigSpec fails if the pace and the cadence
    // in movies-gitops/worker/overlays/es/patch.yaml ever drift apart.
    HostPolicy(
      Set("sensacine.com"),
      minRequestInterval = Some(Every1400Millis),
      paceKnob           = Some(PaceKnob.Sensacine),
    ),

    // Flicks (www.flicks.co.uk) — 500 UK venues, each fanning out one sessions
    // request per advertised day (~36 at the measured ~35 days/venue, so ~18k
    // requests per cycle) onto ONE origin. It was 843 venues until the chains went
    // own-site-primary on 2026-07-27; they now only reach flicks after 6h of a
    // failing primary. Like Filmstarts this was UNPACED, so the
    // 4-worker pool's fan-out delivered those in bursts Flicks answered with 429 —
    // panel-14 of kinowo-worker-diag showed a steady ~3-4% throttle spiking to
    // ~100% (pace-report: "8 requests, 8 throttled, pace=unpaced"). Worse than
    // Filmstarts', Flicks' limiter answers with Retry-After: 300-600s, so a burst
    // costs whole venue-days: ThrottledHttpFetch's 4 retries all fell inside that
    // window and the chunk was dropped (data loss + retry churn back onto the
    // queue). The 429s were purely self-inflicted (no 403s → not a Fly-ASN block),
    // so pacing the origin is the fix. 200ms (~5 req/s) is just under the ~6.4
    // req/s the unpaced pool averaged, but — the point — it SERIALISES the fan-out
    // so the concurrent bursts that trip the limiter never form. The pace is GLOBAL
    // per host (PacedHttpFetch: one token bucket, not one per worker), so it
    // sets the sweep length: ~18k requests x 200ms = ~60min, and the UK overlay's
    // cadence must exceed that (the same pace↔cadence coupling DE has;
    // WorkerScrapeCadenceConfigSpec locks both). KINOWO_FLICKS_PACE_MS retunes it
    // live: if 200ms still throttles, step it down (and bump the cadence to match).
    //
    // The cadence is 420min, so that ~60min sweep leaves the pacer idle ~86% of the
    // time: ~62k requests/day at this origin. Keep it that way. An hourly cadence was
    // tried on 2026-07-28 and reverted the same day — it made the sweep exactly fill
    // its window, putting this pacer at a 100% duty cycle: a sustained ~5 req/s,
    // ~432k requests/day, against ONE third-party origin. The 200ms was tuned against
    // BURST-shaped 429s, and a flat 24/7 load is a different profile — a longer-window
    // quota (hourly/daily) would surface there rather than in the burst behaviour it
    // was fitted to. If the cadence is ever shortened again, watch panel-14 of
    // kinowo-worker-diag for the throttle % rather than assuming this pace still holds.
    HostPolicy(
      Set("flicks.co.uk"),
      minRequestInterval = Some(Every200Millis),
      paceKnob           = Some(PaceKnob.Flicks),
    ),
    // Flicks' US market (`flicks.us`) — the SAME platform on a different ccTLD,
    // and it needs its own row precisely BECAUSE it is a different host.
    //
    // The two markets are INDEPENDENT — at all three layers, and the third was
    // MEASURED rather than assumed (2026-08-30, before the US rollout):
    //   1. our pace gate (PacedHttpFetch) buckets by full lowercased
    //      hostname, so the two hosts hold separate slot queues;
    //   2. our 429 back-off (ThrottledHttpFetch) keys the same way, so a
    //      `Retry-After: 300-600s` earned on one host cannot stall the other;
    //   3. THE ORIGIN appears to throttle per zone rather than per client IP.
    //      Driving flicks.us at 3-4.3 req/s across 30 concurrent workers (~1300
    //      requests) left flicks.co.uk polled alongside it completely flat — p50
    //      1.3s, p90 1.8s, max 2.0s, zero non-200s in 56 control polls,
    //      indistinguishable from its ~1.0s idle baseline — while the US host
    //      being hammered degraded to p50 3.7s / p90 13.2s / p99 39.6s in the
    //      same window. Note the LIMIT of that evidence: the US host only ever
    //      STALLED, it never returned a hard 429/403, so what is measured is
    //      "US load at production-like rates does not touch the UK", not "a
    //      fully blocked US leaves the UK clean". The asymmetry is strong
    //      evidence for per-zone limiting; it is not proof.
    // Layers 1 and 2 are decisive on their own, though, and they are the ones we
    // control: even if the origin turned out to share a quota, our own gates keep
    // the two sweeps from spending each other's budget or inheriting each other's
    // back-off.
    //
    // Note HOW this origin throttles: it STALLS connections rather than
    // answering 429. Its effective throughput plateaus at ~3-5 req/s no matter
    // the concurrency (10 workers → 2.88 req/s, 30 workers → 3.14 req/s), so
    // there is no faster pace to buy here — extra egress IPs would not raise it,
    // because the ceiling is per zone, not per IP.
    //
    // The flip side of host-keying is that policy rows match by host SUFFIX —
    // `flicks.co.uk` does not match `flicks.us` — so without this row the US
    // host would be entirely UNPACED, which is the exact condition that produced
    // the UK's self-inflicted 429 storm above, at six times the venue count.
    //
    // Same 200ms as the UK, and the measurement above says that IS the ceiling:
    // the origin plateaus at ~3-5 req/s and absorbs anything more by stalling,
    // so a shorter interval would buy latency, not throughput. It sets the sweep
    // length — ~5000 venues x ~36 requests x 200ms is a ~10h sweep, which is why
    // the US cadence is 840min rather than the UK's 420. See the US worker
    // overlay, and WorkerScrapeCadenceConfigSpec, which locks pace to cadence.
    //
    // What the two markets DO still share is the residential egress: both leave
    // over the Decodo pool, so the same IPs would carry both sweeps unless the US
    // worker is given its own. That coupling is addressed at the egress
    // (`WorkerWiring.flicksFetch` / `residential-proxy.properties`), not here —
    // this pacer cannot see which IP a request leaves on.
    HostPolicy(
      Set("flicks.us"),
      minRequestInterval = Some(Every200Millis),
      paceKnob           = Some(PaceKnob.FlicksUs),
    ),

    // ── US mid-tier chain origins ────────────────────────────────────────────
    // Each of the three rows below exists because rows match by host SUFFIX and
    // NOTHING here matches these hosts otherwise — `showcasecinemas.co.uk` does
    // not cover `showcasecinemas.com`, and no row at all means NO PACE. That is
    // the precise condition that produced the UK's self-inflicted 429 storm on
    // flicks.co.uk (see the long note above), so a new chain origin gets a row in
    // the same commit that starts fetching it, not after the first incident.
    //
    // These are all far LIGHTER than the aggregator they take work away from,
    // which is the whole point of moving the venues: 40 Alamo venues cost 40
    // requests a sweep (one per venue — the venue's entire programme comes back
    // in a single response) and the 39 Webedia venues cost 78 (catalogue +
    // schedule), against the ~36 per venue those same 79 venues were costing on
    // flicks.us. So the pace is a courtesy bound on a small load, not a throttle
    // fitted to an observed limit — none of the three has shown one. Each still
    // names its own knob so it can be tightened from /admin/config without a
    // redeploy if that ever changes.
    //
    // 500ms (2 req/s) is the rate the reconnaissance ran at, which every one of
    // these origins served without a single 403, 429 or stall. A 40-request
    // sweep at that pace is 20 seconds, so there is no cadence coupling to worry
    // about here the way there is for Flicks and Filmstarts — the sweep is
    // negligible against any cadence the US worker could plausibly run.
    HostPolicy(
      Set("drafthouse.com"),
      minRequestInterval = Some(Every500Millis),
      paceKnob           = Some(PaceKnob.Alamo),
    ),
    HostPolicy(
      Set("showcasecinemas.com"),
      minRequestInterval = Some(Every500Millis),
      paceKnob           = Some(PaceKnob.ShowcaseUs),
    ),
    HostPolicy(
      Set("landmarktheatres.com"),
      minRequestInterval = Some(Every500Millis),
      paceKnob           = Some(PaceKnob.Landmark),
    ),

    // ── Ocine (Spain) venue ticketing servers ────────────────────────────────
    // Every Ocine venue runs its OWN box-office server on premises
    // (`tickets.ocine<venue>.es`, residential-ISP addresses), so this one row
    // names 26 hosts — and the pace gate buckets by full hostname (port
    // aside: Porto Pi serves on :8444), so each server is paced on its own. A
    // sweep costs a venue one listing call plus one per film (~15-30), a small
    // load, but on hardware that answers a listing in 2-9s and occasionally
    // times a detail out: 1s keeps us to a trickle per server. Same courtesy
    // bound as the US chains above, not a throttle fitted to an observed limit
    // — none has 429'd. Must list exactly the hosts
    // `SpanishRoster.ocineServerByCinema` maps (from `data/spain/ocine.json`);
    // `CinemaScraperCatalogSpec` fails on a venue whose host has no pace here.
    HostPolicy(
      OcineHosts,
      minRequestInterval = Some(Every1000Millis),
      paceKnob           = Some(PaceKnob.Ocine),
    ),

    // ── taquilla.com (Spain) ───────────────────────────────────────────────
    // The aggregator Spain's chain multiplexes are read from where SensaCine lists
    // no programme (`data/spain/taquilla.json`): one calendar call plus one call
    // per day sold, ~20-30 a venue, all on ONE host, so this row is the whole
    // sweep's pace — 1s keeps ~50 venues to ~25 minutes of a 7h cadence. A
    // courtesy bound like the chains' above; Taquilla has not throttled us (the
    // 2026-10-12 harvest ran 2 req/s with no 429).
    HostPolicy(
      Set("taquilla.com"),
      minRequestInterval = Some(Every1000Millis),
      paceKnob           = Some(PaceKnob.Taquilla),
    ),

    // Kino Sfinks (Kraków) — its per-screening detail pages
    // (`/wydarzenie-…-szczegoly-….html`), fetched by `EnrichDetails` tasks. The
    // site is normally fast (~1.3s measured 2026-09-14), but stalls completely a
    // few times a day: three separate incidents (2026-09-13 21:22, 2026-09-14
    // 05:46 and 09:21 UTC) each show TWO concurrent detail fetches hanging the
    // full 30s default and `ThrottledHttpFetch` pausing the host for 5s after —
    // a whole-site stall, not a page-specific one. Under the 30s default each
    // incident pinned an EnrichDetails worker slot for 30s twice, which is
    // exactly panel-27's recurring p95 spike (baseline ~2-4s → 46.5-50.25s).
    // 8s is well above the healthy ~1.3s call and well below the 30s default, so
    // a stall now times out fast and trips `HostCircuitBreakerHttpFetch`'s
    // cooldown instead of blocking a slot for the full budget — the same fix
    // shape as Helios's REST API above. A cut-off enrichment fetch costs
    // nothing: `EnrichDetailsWork` reports it `Done` unmarked, so the next
    // scrape re-enqueues it.
    HostPolicy(Set("kinosfinks.okn.edu.pl"), requestTimeout = ReadTimeoutDurationofSeconds8),
    // bilety24.pl: ~40 organiser listings on www, the venues' own `<venue>.bilety24.pl` sub-domains, and every
    // film's event page behind them (EnrichDetails). From our egress a page answers in about 1 s (p50 1.0 s, p99 3.7 s,
    // max 4.0 s over 214 requests at 4 concurrent, 2026-11-12), with no 429 or 403 in 14 days of logs: it does not
    // throttle us. But from 2026-11-02 12:30 to 11-09 10:00 one request in a few hundred never answered, day and
    // night, starting and ending inside single worker pods (so on their side). That was ~2,000 sitting out the 30 s
    // default, each pinning a task slot, while the immediate retry of ~80% of them succeeded. 10 s is 2.5x the slowest
    // healthy answer, so a stall now gives up early, the retry runs, and a stalled host trips the breaker sooner.
    HostPolicy(Set("bilety24.pl"), requestTimeout = ReadTimeoutDurationofSeconds10),

    // Wikidata — the identity agreement's Wiki family (searches, film items, their directors' labels), asked by every
    // country's worker from the same egress. Its first hour (2026-10-04) 429'd: five workers each running their four
    // task threads on its backlog, and the breaker's 60 s fast-fail windows deferring whole runs of questions at once.
    // Wikimedia asks a client to keep to serial requests and back off on 429; 2 req/s across the FLEET is that, paced
    // where every worker sees every other's slots (`FleetHostPace`, the fleet database). A question met by a full pace
    // is deferred to its slot, not parked on a thread. KINOWO_WIKIDATA_FLEET_PACE_MS retunes it live. Its SPARQL endpoint
    // (the catalogue take's id mapping, one query a batch of ids) keeps the same pace, in its own host's slots.
    HostPolicy(Set("www.wikidata.org", "query.wikidata.org"),
      fleetMinInterval = Some(Every500Millis),
      fleetPaceKnob    = Some(PaceKnob.WikidataFleet)),
  )

  /** True when `url`'s host matches one of `suffixes` (exact host or a dotted
   *  sub-domain, so www.x matches x but an unrelated *.y does not). Swallows a
   *  malformed URL so routing never changes failure semantics — the subsequent
   *  buildRequest's own URI.create throws it the same way. */
  private def hostMatches(url: String, suffixes: Set[String]): Boolean =
    UrlHost.of(url).exists(host => suffixes.exists(suffix => host == suffix || host.endsWith("." + suffix)))

  /** The first host policy matching `url`, if any. */
  private def policyFor(url: String): Option[HostPolicy] =
    all.find(policy => hostMatches(url, policy.hostSuffixes))

  /** The minimum gap between two outbound requests to `url`'s host, if that host
   *  is paced. `None` — the default for every host without a row naming one —
   *  means [[PacedHttpFetch]] passes the call straight through.
   *
   *  Resolved PER REQUEST rather than baked into the table at class-init, so a
   *  `paceKnob` flip on `/admin/config` takes effect without a worker restart.
   *  The read is a map lookup against the override cache — cheap enough to sit
   *  on the request path, and it only runs for the few hosts that are paced. `pace` is that read: a knob's
   *  live value, given the compiled-in default (`ProcessConfiguration.hostPace`, passed by
   *  `PacedHttpFetch.configuredInterval`). */
  def requestIntervalFor(url: String, pace: (PaceKnob, HostPace) => HostPace): Option[Duration] =
    policyFor(url).flatMap(policy => tuned(policy.minRequestInterval, policy.paceKnob, pace))

  /** The fleet-wide minimum gap between two requests to `url`'s host, if the fleet shares a pace for it
   *  ([[PacedHttpFetch]]); its knob's live value when it names one. */
  def fleetIntervalFor(url: String, pace: (PaceKnob, HostPace) => HostPace): Option[Duration] =
    policyFor(url).flatMap(policy => tuned(policy.fleetMinInterval, policy.fleetPaceKnob, pace))

  /** A row's live pace: its knob's current value if it names one, else the
   *  compiled-in `interval`. The resolver ignores a non-positive or
   *  unparseable override, so a fat-fingered `0` falls back to the default
   *  rather than silently unpacing a host we know we out-run. */
  private def tuned(interval: Option[Duration], knob: Option[PaceKnob],
                    pace: (PaceKnob, HostPace) => HostPace): Option[Duration] =
    knob match {
      case None        => interval
      case Some(named) => Some(pace(named, HostPace(interval.getOrElse(Duration.ZERO))).value)
    }

  /** The connect (TCP+TLS handshake) budget for `url`: the matching host policy's,
   *  else the tight default. */
  def connectTimeoutFor(url: String): Duration =
    policyFor(url).map(_.connectTimeout).getOrElse(DefaultConnectTimeout)

  /** The per-request (response-read) budget for `url`: the matching host policy's,
   *  else the generous default. */
  def requestTimeoutFor(url: String): Duration =
    policyFor(url).map(_.requestTimeout).getOrElse(DefaultRequestTimeout)

  /** The headers `url`'s host demands on every request, if it names any. Empty —
   *  the default for every host without a row naming one — leaves the request
   *  exactly as the defaults built it. */
  def headersFor(url: String): Map[String, String] =
    policyFor(url).map(_.headers).getOrElse(Map.empty)

  /** The HTTP version to offer `url`'s host: the matching row's, else HTTP/1.1. */
  def httpVersionFor(url: String): HttpClient.Version =
    policyFor(url).map(_.httpVersion).getOrElse(DefaultHttpVersion)
}
