# Scrape source policy: a source that blocks us is retired, never bypassed

Decided by the owner, 2026-12-03, after flicks.co.uk answered 403 to every route (direct and residential proxy, CI and
production) from 2026-12-02 and was asked 29,520 times in three days before it was retired (`df70ba7c0d`).

## The rule

1. **A source answering 403 (or a bot challenge) to every route for more than 24 hours is retired from the roster.**
   It is not asked over and over: each request is spent budget, a failed scrape, and noise on `/uptime`.
2. **Never bypass a block.** No Cloudflare, bot-detection or CAPTCHA evasion, no rotating identities to defeat a
   challenge. A route that legitimately works (the venue's own site, an official API, a feed the source publishes,
   the fleet's existing sanctioned egress) is a **new client** on the scrape contract, built and tested like any
   other (`record-client-fixtures` skill), not a workaround of the blocked one.
3. **A person decides**, with the evidence below. Nothing retires itself.

## How "every route for more than 24 h" is measured

- **Signal (alert `ScrapeSourceBlocked`, `infra/nix/files/monitoring/rules/cinema-scrape.rules`):**
  `kinowo_worker_http_total{phase="scrape",outcome="http_403"}` (`HttpOutcome.Http403`, "BLOCKED"). It fires per
  country when 403s are at least 10% of that country's scrape attempts and at least 200 an hour, held for 24 hours.
  It is `severity: warning`, `domain: third-party` (the daily digest). The metric carries no host label (`service` is
  `cinema`), so the alert says a source is blocking, and the person finds which.
- **Evidence to gather before deciding:** (a) the host: VictoriaLogs `country:<cc> "403"` counted by host, and the red
  venue rows on `/<cc>/uptime` grouped by source host (`CinemaScrapeFailureShareHigh` names the same shape sooner);
  (b) every route tried once by hand: direct, the residential proxy leg, any API or feed the source documents; (c) the
  venues that depend on it alone (`UkFeed`-style feed enum, the scraper catalogue) versus those with another source.
  "Every route" means all of them answered 403 or a challenge, in production and in CI, over the whole 24 hours.
- Individual venue questions (Zyte sessions, Wix, closures) are decided per venue by the venue owner of that country;
  this policy is for a whole source.

## What retirement means

- The source's client is wrapped in `RetiredSourceScraper.of(client, reason)` in the country's scraper catalogue
  (`UkScraperCatalog.FlicksRetired` is the pattern): `fetch()` fails at once with a typed `SourceRetired` and asks
  nothing; `awaitingSource` keeps the worker from scheduling it, so nothing fails, retries or pages.
- **Roster rows stay.** Every venue, its page and its stored listing remain (identity and the projection keep reading
  them until the showtimes pass); the venue is still its films' `DetailEnricher`, so the facts identity decides on stay.
  A venue nothing scrapes keeps its last listing and is never pruned by a scrape that did not run.
- What the listing shows: the stored showtimes until they pass, then nothing new until the venue has a scraper of its
  own. Own-site scrapers for the affected venues are queued as new clients (rule 2), each keeping every detail and
  every day its source offers (CLAUDE.md, "Cinema scrapers: every day, every detail").
- The retirement is a normal change: `DecoratorTransparencySpec` holds `awaitingSource` through every decorator; the
  reason string names the source, the date and who decided.

## How a source comes back

When the source answers again (a check by hand, or its own-site successor landing), remove the `RetiredSourceScraper`
wrapper, restore the client's wiring and let the next sweep prove it: `CinemaScrapeOldestAgeHigh` and
`CinemaScrapeFailureShareHigh` stay quiet. If it blocks again for 24 hours, the rule applies again.
