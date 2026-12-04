# fleet.publicProxy option declarations, split out of public-proxy.nix by concept.
{ config, lib, pkgs, ... }:

let
  # The method+path pair every token-admitted request names, written once for `tokenGatedRequests` and `bearerGatedRequests`.
  publicMethodPath = {
    method = lib.mkOption { type = lib.types.str; description = "HTTP method, e.g. \"POST\"."; };
    path = lib.mkOption { type = lib.types.str; description = "Exact public request path -- not a prefix."; };
  };
in
{
  options.fleet.publicProxy = {
    enable = lib.mkEnableOption "a public HTTPS reverse proxy";

    acmeEmail = lib.mkOption {
      type = lib.types.str;
      description = ''
        Where Let's Encrypt sends expiry warnings. Required by the ACME terms; a wrong address here
        means the one notification that a renewal has been failing for weeks goes nowhere.
      '';
    };

    vhosts = lib.mkOption {
      default = { };
      description = ''
        Public hostnames this proxy answers for, keyed by the name itself. Each name is also the
        name a certificate is issued for, so every key must already resolve to this host's public
        address -- ACME's HTTP-01 challenge is served on port 80 of whatever the DNS says, and a
        name pointed elsewhere fails issuance rather than falling back to plain HTTP.
      '';
      type = lib.types.attrsOf (lib.types.submodule {
        options = {
          upstream = lib.mkOption {
            type = lib.types.nullOr lib.types.str;
            default = null;
            description = ''
              host:port to proxy to -- a private-subnet address for a service on another fleet host,
              or 127.0.0.1:<nodePort> for a workload on this host's own k3s node.

              May stay null when `pathUpstreams` is set: the vhost then publishes ONLY those
              prefixes and answers 404 to everything else. That is how a service is exposed by its
              read paths alone -- see `requireGoogleLogin`.
            '';
          };

          upstreamRestartGrace = lib.mkOption {
            type = lib.types.nullOr lib.types.str;
            default = null;
            example = "30s";
            description = ''
              How long a request to `upstream` keeps retrying the dial (Caddy's `lb_try_duration`)
              before it is answered 502. Null: it is answered 502 at once.

              FOR AN UPSTREAM THE SWITCH RESTARTS. grafana.service is restarted by every closure
              that changes a dashboard or contact point (its provisioning store path is in
              ExecStart) and takes 12-18 s to listen again; every request in that window was a 502
              and a Caddy ERROR line (2026-11-02, 11-05, 11-11). A held request answers late
              instead. Only a REFUSED dial is retried -- a request the upstream accepted is never
              sent twice.
            '';
          };

          requireGoogleLogin = lib.mkOption {
            type = lib.types.bool;
            default = false;
            description = ''
              Admit only a signed-in Google account from `fleet.googleSso.allowedEmails`.

              THE THIRD THING A PROXY CAN DO. This asks WHO is asking, so the answer can be
              revoked for one person, carries whatever second factor the account has, and is
              logged by Google rather than by nobody. It replaced a shared `basicAuth` option on
              2026-09-07, which answered only "does this request know the string" -- that option
              is gone rather than left beside this one, because leaving it would have invited the
              weaker door to be reached for again.

              THE SIGN-IN ITSELF MUST NOT REQUIRE SIGNING IN, which is the one way this arrangement
              deadlocks: `/oauth2/*` is served by the proxy and is excluded, in written order, by
              the `route` the emission below wraps everything in. Without that `route` the exclusion
              depends on where Caddy happens to sort `forward_auth` against `handle`, and the
              symptom of losing that race is a redirect loop between the door and the doorbell.
            '';
          };

          extraConfig = lib.mkOption {
            type = lib.types.lines;
            default = "";
            description = ''
              Extra Caddy directives for this vhost, emitted before the upstream or redirect.

              Caddy sorts directives into its own canonical order rather than the order written,
              so a `redir` here still takes effect ahead of the `reverse_proxy` below regardless
              of where it appears. That is what makes a partial redirect expressible: send some
              paths elsewhere and proxy the rest.
            '';
          };

          ssoExemptRequests = lib.mkOption {
            type = lib.types.listOf (lib.types.submodule {
              options = {
                method = lib.mkOption { type = lib.types.str; description = "HTTP method, e.g. \"POST\"."; };
                path = lib.mkOption { type = lib.types.str; description = "Exact request path, e.g. \"/api/annotations\" -- not a prefix."; };
              };
            });
            default = [ ];
            description = ''
              Method+path pairs admitted straight to `upstream`, bypassing the Google-login
              `forward_auth` gate even when `requireGoogleLogin` is set.

              EXISTS FOR A CALLER THAT HOLDS ITS OWN CREDENTIAL BUT NO BROWSER SESSION -- a CI job
              carrying a Bearer token, which `forward_auth` cannot honour because it asks Google,
              not the upstream, who is calling. The upstream still authenticates the request itself
              (Grafana checks the token against its own service accounts); this option only removes
              the SSO hop that request could never complete. `auth.kinowo.net`'s own `/oauth2/*`
              exclusion is the same technique, generalised -- see `googleLoginBlock` below.

              ⚠️ EACH ENTRY IS A REAL, PERMANENT HOLE IN THE SSO DOOR FOR THAT EXACT METHOD+PATH.
              Keep this list to exactly the requests that need it. A wildcard path here would
              expose the whole upstream unauthenticated in every way `upstream`'s own auth does not
              cover.
            '';
            example = [{ method = "POST"; path = "/api/annotations"; }];
          };

          tokenGatedRequests = lib.mkOption {
            type = lib.types.listOf (lib.types.submodule {
              options = {
                inherit (publicMethodPath) method path;
                upstream = lib.mkOption { type = lib.types.str; description = "host:port the admitted request is proxied to."; };
                upstreamPath = lib.mkOption { type = lib.types.str; description = "The path the request is rewritten to before it is proxied."; };
                authUri = lib.mkOption {
                  type = lib.types.str;
                  description = ''
                    A GET on the vhost's own `upstream` that answers 2xx for a credential it accepts
                    and 401 otherwise, e.g. Grafana's "/api/org".
                  '';
                };
              };
            });
            default = [ ];
            description = ''
              Method+path pairs that bypass the Google-login gate like `ssoExemptRequests`, but go to
              a DIFFERENT upstream that has no authentication of its own -- after the vhost's own
              `upstream` has vouched for the request's credential at `authUri`.

              EXISTS SO CI CAN WRITE METRICS WITHOUT A SECOND SECRET. Prometheus's OTLP receiver
              accepts anything; Grafana already knows CI's service-account token (the deploy
              marker's). So the request is shown to Grafana first (`forward_auth`), and only a 2xx
              lets it through to Prometheus.

              The `X-Auth-Request-*` headers are stripped before Grafana is asked: Grafana trusts
              them from this proxy's address (`auth.proxy`), so a caller could otherwise name any
              allowed email in a header and be vouched for without a token at all.
            '';
            example = [{ method = "POST"; path = "/ci/otlp/v1/metrics"; upstream = "10.20.0.11:9090"; upstreamPath = "/api/v1/otlp/v1/metrics"; authUri = "/api/org"; }];
          };

          bearerGatedRequests = lib.mkOption {
            type = lib.types.listOf (lib.types.submodule {
              options = {
                inherit (publicMethodPath) method path;
                upstream = lib.mkOption { type = lib.types.str; description = "host:port the admitted request is proxied to, at the same path."; };
                tokenFile = lib.mkOption {
                  type = lib.types.str;
                  description = ''
                    Path on the host of a file holding the one accepted bearer token, exactly, no trailing
                    newline (a sops-nix secret, owned by caddy). Read by Caddy on every request, so a rotated
                    secret needs no reload.
                  '';
                };
                maxBodyBytes = lib.mkOption {
                  type = lib.types.str;
                  default = "8MB";
                  description = "Request body cap (Caddy `request_body max_size`): a larger body is a 413, never read to the end.";
                };
                maxConnections = lib.mkOption {
                  type = lib.types.ints.positive;
                  default = 4;
                  description = ''
                    Concurrent connections to the upstream (`max_conns_per_host`): the rate bound. Caddy core has
                    no request-rate limiter (that is a third-party plugin), so what is bounded is how many
                    inserts run at once; the rest answer 503 and a shipper retries.
                  '';
                };
              };
            });
            default = [ ];
            description = ''
              Method+path pairs that bypass the Google-login gate and are admitted by ONE static bearer
              token, straight to a store with no authentication of its own -- the write-only door.

              EXISTS FOR A WRITER WITH NO BROWSER AND NO ssh: agentctl ships its check records and queue
              segments to VictoriaLogs' `/insert/jsonline` over HTTPS with `Authorization: Bearer <token>`.
              Only the exact method+path is published, so the token buys INSERTING and nothing else: a
              read, a delete or any other path on this vhost still asks Google, and the store's own
              `/delete` and `/select` are never reachable through the token.

              A missing, empty or wrong `Authorization` is a 401 before the body is read.
            '';
            example = [{ method = "POST"; path = "/insert/jsonline"; upstream = "10.20.0.11:9428"; tokenFile = "/run/secrets/ingest/token"; }];
          };

          pathUpstreams = lib.mkOption {
            type = lib.types.attrsOf lib.types.str;
            default = { };
            description = ''
              Upstreams for PATH PREFIXES of this vhost, keyed by the prefix (`"/uk"`), for a name
              that fronts several independent deployments instead of one. Each becomes a terminal
              Caddy `handle` matching the prefix and everything under it, and `upstream` /
              `redirectTo` become the fallback for whatever no prefix claimed — wrapped in a
              `handle` of its own so the precedence is written down rather than inferred from
              Caddy's directive order. With neither set, the fallback is a 404: the vhost
              publishes these prefixes and nothing else.

              This exists because the Showtimes countries share one domain and are told apart by a
              leading path segment (`showtimes.cc/uk/…`), each still its own pod against its own
              database. The alternative — one pod serving four countries — would mean one process
              against four databases.

              A bare prefix with no trailing slash (`/uk`) is redirected to `/uk/`: the app is
              MOUNTED at `/uk/` (`play.http.context`), so `/uk` matches no route and would 404 on
              the one URL a person is most likely to type.
            '';
            example = { "/uk" = "127.0.0.1:30912"; };
          };

          crawlerThrottle = lib.mkOption {
            default = null;
            description = ''
              Answer 429 to a named crawler on the FACETED LISTING paths, instead of rendering them.

              These paths (`/{city}/movies?cast=…`, and the Polish `/{city}/filmy`) are already
              `Disallow`ed in the app's robots.txt: they are UI state, not content, and the facet
              space is combinatorial -- city x every cast member -- so there is no finite set of
              them to finish crawling. A crawler that honours robots.txt never arrives here and
              never sees this. One that does not, does.

              WHY 429 AND NOT 404. A 404 makes each request cheap, which is most of the win, but it
              says nothing about RATE -- the crawler keeps discovering facet links in our own HTML
              and keeps asking. 429 with `Retry-After` is the signal Meta documents its crawlers as
              backing off from, so it reduces the arrival rate rather than only the cost of each
              arrival.

              WHY AT THE PROXY AND NOT IN THE APP. Two reasons, and the second is the one that is
              easy to miss: the request never reaches the JVM (no read-model query, no multi-MB
              render), AND it never reaches `WebHttpMetrics`, so it does not add a permanent 4xx
              floor to the error-share panel -- the exact confusion web-errors.rules exists to
              explain.

              Matched by USER-AGENT SUBSTRING, so it is deliberately narrow: Meta's share-preview
              agent is `facebookexternalhit`, a different string on different paths, and stays
              untouched. So do the film pages, which are the content we want indexed.
            '';
            example = { userAgents = [ "meta-externalagent" ]; };
            type = lib.types.nullOr (lib.types.submodule {
              options = {
                userAgents = lib.mkOption {
                  type = lib.types.listOf lib.types.str;
                  description = ''
                    User-agent substrings to throttle. Each becomes one wildcard `header User-Agent`
                    line in a single matcher, which Caddy ORs together.
                  '';
                };
                listingPaths = lib.mkOption {
                  type = lib.types.listOf lib.types.str;
                  default = [ "movies" "filmy" ];
                  description = ''
                    The final path segment of a faceted listing, in every language this domain
                    serves it under. The country prefixes are NOT listed here -- they are read off
                    `pathUpstreams`, so a new country cannot be onboarded into an unthrottled hole.
                  '';
                };
                retryAfterSeconds = lib.mkOption {
                  type = lib.types.ints.positive;
                  default = 3600;
                  description = ''
                    The `Retry-After` a throttled crawler is handed. An hour: long enough to matter
                    against a crawler running for days, short enough that a mistake here expires on
                    its own rather than needing a deploy to undo.
                  '';
                };
              };
            });
          };

          shareCardsDir = lib.mkOption {
            type = lib.types.nullOr lib.types.str;
            default = null;
            example = "/var/lib/kinowo/share-cards";
            description = ''
              Serve `/share-cards/<cc>/<file>.jpg` straight off this directory, ahead of every
              upstream, redirect and path prefix on the vhost.

              THE SHARE CARDS ARE FILES, NOT A ROUTE. The worker renders each film's og:image to ONE
              file, `<dir>/<cc>/<film>.jpg` on this host (a hostPath volume in movies-gitops' worker
              overlays; `<film>` is `[a-z0-9]+` -- the film id, or a digest of a legacy one), and
              overwrites it in place (tmp + rename) on every re-render, so this path is always the
              latest card and nothing old is left behind. The read model carries
              `<film>.jpg?v=<version>`; the web only ever emits that URL. So a card request never reaches a JVM -- which is the point: the
              JVM-rendered cards are what AhrefsBot turned into seven web-pl OOM kills on
              2026-09-21.

              WHAT IT ANSWERS, and test_public_proxy.sh asks each of these of the real Caddy:
                - a file that exists, at exactly `/share-cards/<two lowercase letters>/<name>.jpg`,
                  whatever its query string. With `?v=` it is `Cache-Control: public,
                  max-age=31536000, immutable`; without one (nothing the site links to -- a crawler
                  guessing the path) `public, max-age=300`, since the file behind the bare path
                  changes with every re-render. Immutable is true PER URL: the `?v=<version>` names the card's
                  content, a changed card gets a new `v`, and Cloudflare keys its cache on the whole
                  URL, query included (checked 2026-09-24: `?v=a` MISS then HIT, `?v=b` MISS). A
                  stale `v` still gets the latest bytes, which is what a preview wants;
                - a CITY card (`<cc>/city-<slug>.jpg`, each city's card, re-rendered weekly by the
                  worker) that is not on disk yet: a 302 to the app's `/share-card-fallback/<cc>`,
                  which sends it on to the country's home card;
                - 404 for EVERYTHING ELSE under `/share-cards/`: a missing film card, a directory (never
                  listed), a `.jpg.tmp` the worker is still writing, any dot-named segment (the
                  worker's `.posters/` and `.base/` caches live beside the cards and are not public), and any
                  deeper or shallower path. The whole prefix is claimed here, so none of it falls
                  through to the app either.
              Traversal is closed twice over: the matcher admits exactly two plain segments, and
              `file_server` joins the path under its root with Caddy's sanitising join regardless.

              NOT UNDER A COUNTRY PREFIX. `/uk/share-cards/...` is the UK app's path, not this one;
              the cards are addressed by `<cc>` in the path, on every vhost alike.
            '';
          };

          originCertificate = lib.mkOption {
            type = lib.types.nullOr (lib.types.submodule {
              options = {
                certFile = lib.mkOption { type = lib.types.path; description = "PEM certificate, world-readable."; };
                keyFile  = lib.mkOption { type = lib.types.str;  description = "Path to the PEM key on the host, readable by caddy."; };
              };
            });
            default = null;
            description = ''
              Serve a FIXED certificate for this vhost instead of getting one from Let's Encrypt.

              This exists for one shape: a name that is only ever reached through a CDN. Cloudflare
              in `Full (strict)` mode validates the origin certificate against ITS OWN Origin CA, so
              a Cloudflare Origin certificate is trusted there and lasts fifteen years -- which takes
              renewal off the critical path entirely. That matters more under a CDN than without one:
              a failed ACME renewal in front of `strict` is not a browser warning any more, it is a
              526 and the site is down.

              ⚠️ NEVER ON A NAME BROWSERS REACH DIRECTLY. An Origin CA certificate is trusted by
              Cloudflare and by nothing else, so a visitor arriving at a dns-only name would get a
              certificate their browser rejects outright. On this fleet that means it belongs on the
              product vhosts (which are proxied) and NOT on `grafana` / `headlamp`, which are
              dns-only and live on monitoring-1 in any case.

              ACME still runs for every vhost that does not set this, so the two coexist.
            '';
          };

          redirectTo = lib.mkOption {
            type = lib.types.nullOr lib.types.str;
            default = null;
            description = ''
              Public hostname to 301 to instead of proxying, path and query preserved. This is how
              the `www.` spelling of a name is served: it still needs its own vhost (and so its own
              certificate, because the redirect itself is delivered over TLS -- a browser that
              already knows the HSTS policy will not follow a redirect it cannot validate first),
              but it runs no upstream.
            '';
          };
        };
      });
    };
  };
}
