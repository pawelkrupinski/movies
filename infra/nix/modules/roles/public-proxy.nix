# THE PUBLIC HTTP SURFACE ON THIS FLEET, and the only deliberate exception to a convention that is
# otherwise absolute here: every other service binds the private subnet, and the only port open at
# the Hetzner edge is 22.
#
# WHAT IT PUBLISHES. Two different things on two different hosts, and the distinction is worth
# keeping straight:
#
#   monitoring-1   Grafana, Headlamp, VictoriaLogs and Alertmanager -- everything on this host a
#                  PERSON operates through a browser session, as opposed to a wire-protocol
#                  endpoint an ssh tunnel and curl already serve fine (see the next paragraph). Of
#                  the three things a reverse proxy can do -- terminate TLS, route, and
#                  authenticate -- the first two are all a service with its own login needs, which
#                  is the bar Grafana and Headlamp clear. VictoriaLogs authenticates nobody, so the
#                  proxy does the third for it: Google, via `requireGoogleLogin` and
#                  roles/google-sso.nix. It is still restricted to its READ paths (`pathUpstreams`
#                  with no `upstream`, so everything outside `/select` is a 404), because a door is
#                  not a reason to publish an API that can ingest and delete. Alertmanager gets the
#                  same door WITHOUT that restriction (added 2026-09-19, so the "Silence or inspect"
#                  link in an alert email works from wherever the email is read): the reason to open
#                  it IS to silence or inspect an alert, an admin action same as the ones Grafana's
#                  own login already grants, so it clears the same bar rather than a lesser one.
#
#                  Prometheus, the k3s apiserver, node_exporter and mongod stay private -- nobody
#                  browses these day to day, each is reached the same way regardless of who is
#                  asking, and `ssh -N -L <port>:10.20.0.11:<port> root@<host>` already answers that
#                  with no open port at all.
#
#   k3s-worker-1   the PRODUCT: kinowo.net, the showtimes.cc apex, and the per-country path
#                  prefixes beneath it. These are meant to be public, they authenticate their own
#                  admin pages, and they proxy to NodePorts on 127.0.0.1 because the pods run on
#                  that same host.
#
# WHY MULTIPLE VHOSTS RATHER THAN ONE. This module used to take a single `hostName`/`upstream`
# pair, which was right while the fleet published exactly one thing. The product needs several
# names on one host, so the option is an attrset keyed by public hostname -- and, since the
# Showtimes countries share a name and are told apart by a path segment, one of those keys fans
# out again over `pathUpstreams`. The alternative -- an ingress
# controller plus cert-manager inside k3s -- buys Kubernetes-native Ingress objects at the cost of
# two more controllers and a LoadBalancer story on a cluster that has servicelb disabled, to do
# what fifteen lines of Caddy already do here.
{ config, lib, pkgs, ... }:

let
  cfg = config.fleet.publicProxy;

  # READ OFF THE SSO ROLE RATHER THAN REPEATED HERE, so the port and the prefix have one home. A
  # vhost that asks for `requireGoogleLogin` on a host where that role is off is caught by the
  # assertion below rather than by a 502 at the door.
  googleSso = {
    listenAddress = config.fleet.googleSso.listenAddress;
    proxyPrefix = "/oauth2";
  };

  # PATHS NO PROXIED UPSTREAM PUBLISHES, answered 404 by this proxy on every vhost with an upstream
  # -- 404 and not 403, so the answer does not confirm there is anything behind it.
  #
  # `/metrics` is the apps' Prometheus exposition: request counts, heap, queue depths, per-cinema
  # scrape health -- an inventory of the system's internals, served to anyone who asked until
  # 2026-10-13. Nothing needs it through here. The fleet's Prometheus scrapes every app at its pod's
  # NodePort on the private network (10.20.0.12:309xx, files/monitoring/scrape-kinowo-apps.yaml) and
  # Grafana, Alertmanager and VictoriaLogs at their private listen addresses (prometheus.yaml), so
  # none of those scrapes passes this proxy. `/health` and `/ready` are deliberately NOT here: they
  # say no more than a page load does.
  privatePaths = [ "/metrics" ];
in
{
  imports = [ ./public-proxy-options.nix ];

  config = lib.mkIf cfg.enable {
    assertions = lib.mapAttrsToList (host: v: {
      # Catches the two ways a vhost is silently wrong: nothing to serve (Caddy would answer an
      # empty 200 for the site, which looks like the app returning a blank page) and both
      # `upstream` and `redirectTo` set (the redirect wins and the upstream is dead config nobody
      # notices). A vhost with only `pathUpstreams` is the deliberate third shape: those prefixes
      # are published and the rest is a 404.
      assertion = !(v.upstream != null && v.redirectTo != null)
        && (v.upstream != null || v.redirectTo != null || v.pathUpstreams != { });
      message = "fleet.publicProxy.vhosts.\"${host}\" must set `upstream`, `redirectTo`, or at least one `pathUpstreams` entry -- and never both `upstream` and `redirectTo`.";
    }) cfg.vhosts
    ++ lib.mapAttrsToList (host: v: {
      # A vhost cannot ask for a door this host is not running. Without this the emission is
      # syntactically fine and every request to that name gets a 502 from a `forward_auth` pointed
      # at a port with nothing behind it -- which reads as "the app is down", not "the login is".
      assertion = !v.requireGoogleLogin || config.fleet.googleSso.enable;
      message = ''
        fleet.publicProxy.vhosts."${host}" sets `requireGoogleLogin`, but this host does not enable
        `fleet.googleSso`, so there is nothing at ${googleSso.listenAddress} to ask.
      '';
    }) cfg.vhosts
    ++ lib.mapAttrsToList (host: v: {
      # `ssoExemptRequests` routes straight to `upstream` by name -- nothing to route to on a
      # vhost that only sets `pathUpstreams`, and nothing to exempt on one with no login gate.
      assertion = v.ssoExemptRequests == [ ] || (v.requireGoogleLogin && v.upstream != null);
      message = ''
        fleet.publicProxy.vhosts."${host}" sets `ssoExemptRequests`, which needs both
        `requireGoogleLogin` (there is no gate to bypass otherwise) and `upstream` (the address it
        routes an exempted request to).
      '';
    }) cfg.vhosts
    ++ lib.mapAttrsToList (host: v: {
      # `tokenGatedRequests` asks the vhost's `upstream` to vouch, and bypasses a gate that has to
      # exist -- the same two needs as an exemption.
      assertion = v.tokenGatedRequests == [ ] || (v.requireGoogleLogin && v.upstream != null);
      message = ''
        fleet.publicProxy.vhosts."${host}" sets `tokenGatedRequests`, which needs both
        `requireGoogleLogin` and `upstream` (the service asked to vouch for the credential).
      '';
    }) cfg.vhosts
    ++ lib.mapAttrsToList (host: v: {
      # A bearer-gated path is a hole in the Google door, so there must be a door to bypass.
      assertion = v.bearerGatedRequests == [ ] || v.requireGoogleLogin;
      message = ''
        fleet.publicProxy.vhosts."${host}" sets `bearerGatedRequests`, which needs `requireGoogleLogin`
        (a vhost with no login gate has nothing for a token door to be the exception to).
      '';
    }) cfg.vhosts;

    security.acme = {
      acceptTerms = true;
      defaults.email = cfg.acmeEmail;
    };

    services.caddy = {
      enable = true;

      # Caddy rather than nginx, for one reason that matters on a fleet nobody watches daily: it
      # obtains and RENEWS every certificate itself, with no timer to forget, no reload hook to get
      # wrong, and no separate acme.sh state to go stale. The config below is the entire deployment.
      virtualHosts = lib.mapAttrs (host: v:
        let
          # One terminal `handle` per path prefix, plus the bare-prefix redirect that keeps
          # `https://showtimes.cc/uk` (no trailing slash) working against an app mounted at
          # `/uk/`. Emitted in the attrset's own (sorted) order; the prefixes are disjoint, so
          # the order is irrelevant beyond being deterministic.
          pathBlocks = lib.concatStringsSep "\n" (lib.mapAttrsToList (prefix: upstream: ''
            redir ${prefix} ${prefix}/ permanent
            handle ${prefix}/* {
              reverse_proxy ${upstream}
            }
          '') v.pathUpstreams);

          # The dial retry that rides over an upstream restart (`upstreamRestartGrace`), inside
          # every block that proxies to `upstream`.
          restartGrace = lib.optionalString (v.upstreamRestartGrace != null) ''
            lb_try_duration ${v.upstreamRestartGrace}
            lb_try_interval 250ms
          '';

          fallback = if v.redirectTo != null
            then ''redir https://${v.redirectTo}{uri} permanent''
            else if v.upstream != null
            then (if v.upstreamRestartGrace == null then ''reverse_proxy ${v.upstream}''
                  else ''
                    reverse_proxy ${v.upstream} {
                      ${restartGrace}
                    }
                  '')
            else ''respond 404'';

          # GOOGLE, ASKED ON EVERY REQUEST THAT IS NOT THE SIGN-IN ITSELF.
          #
          # `forward_auth` sends the request's headers to oauth2-proxy's `/oauth2/auth`, which
          # answers 202 for a valid session and 401 otherwise, and copies the identity it returns
          # onto the request that then goes upstream -- which is how Grafana learns who signed in
          # without a second login.
          #
          # THE 401 IS TURNED INTO A REDIRECT rather than shown. The default would hand a browser a
          # bare 401 body, which is a dead end for a person; `/oauth2/start` with the original URL
          # in `rd` sends them to Google and back to the page they asked for.
          # ONE `handle` PER EXEMPTED METHOD+PATH, same technique as the `/oauth2/*` block below and
          # emitted before it for the same reason: a `handle` that matches is terminal, so it must
          # be written ahead of `forward_auth` or the exemption never takes effect. Goes straight to
          # `upstream` -- the door this bypasses is Google's, not the upstream's own.
          #
          # THE SIGN-IN PROXY'S IDENTITY HEADERS ARE STRIPPED on the way past it. Grafana's
          # `auth.proxy` believes `X-Auth-Request-Email` from this proxy's address, and on these
          # paths `forward_auth` never ran to overwrite it -- so a caller's own copy would sign
          # them in as whoever it names, token or no token.
          ssoExemptBlock = lib.concatStrings (lib.imap0 (i: e: ''
            @ssoExempt${toString i} {
              method ${e.method}
              path ${e.path}
            }
            handle @ssoExempt${toString i} {
              reverse_proxy ${v.upstream} {
                header_up -X-Auth-Request-Email
                header_up -X-Auth-Request-User
                ${restartGrace}
              }
            }
          '') v.ssoExemptRequests);

          # ONE `handle` PER TOKEN-GATED METHOD+PATH, emitted beside the exemptions and for the same
          # reason. `route` keeps the written order: ask the vhost's upstream about the credential,
          # then rewrite and proxy.
          tokenGatedBlock = lib.concatStrings (lib.imap0 (i: e: ''
            @tokenGated${toString i} {
              method ${e.method}
              path ${e.path}
            }
            handle @tokenGated${toString i} {
              route {
                forward_auth ${v.upstream} {
                  ${restartGrace}
                  uri ${e.authUri}
                  header_up -X-Auth-Request-Email
                  header_up -X-Auth-Request-User
                }
                rewrite * ${e.upstreamPath}
                reverse_proxy ${e.upstream} {
                  header_up -X-Auth-Request-Email
                  header_up -X-Auth-Request-User
                }
              }
            }
          '') v.tokenGatedRequests);

          # ONE `handle` PER BEARER-GATED METHOD+PATH, emitted with the exemptions and for the same reason
          # (a matching `handle` is terminal, so it must be written ahead of `forward_auth`). `route` keeps
          # the written order, which is the whole rule: refuse a bad token FIRST (401, body unread), then
          # cap the body, then proxy with a bounded number of upstream connections.
          #
          # THE TOKEN IS COMPARED AGAINST `{file.<path>}`, read at request time, so it is never in the
          # Caddyfile or the nix store. An unreadable file reads as empty, and an empty token must admit
          # nobody: Go trims a header value's trailing space, so `Authorization: Bearer ` arrives as
          # `Bearer` and cannot equal `Bearer ` -- test_public_proxy.sh pins it.
          bearerGatedBlock = lib.concatStrings (lib.imap0 (i: e: ''
            @bearerGated${toString i} {
              method ${e.method}
              path ${e.path}
            }
            handle @bearerGated${toString i} {
              route {
                @badBearer${toString i} {
                  not header Authorization "Bearer {file.${e.tokenFile}}"
                }
                respond @badBearer${toString i} "unauthorized" 401
                request_body {
                  max_size ${e.maxBodyBytes}
                }
                reverse_proxy ${e.upstream} {
                  header_up -X-Auth-Request-Email
                  header_up -X-Auth-Request-User
                  transport http {
                    max_conns_per_host ${toString e.maxConnections}
                  }
                }
              }
            }
          '') v.bearerGatedRequests);

          googleLoginBlock = lib.optionalString v.requireGoogleLogin ''
            ${ssoExemptBlock}
            ${tokenGatedBlock}
            ${bearerGatedBlock}
            handle ${googleSso.proxyPrefix}/* {
              reverse_proxy ${googleSso.listenAddress}
            }

            forward_auth ${googleSso.listenAddress} {
              uri ${googleSso.proxyPrefix}/auth
              copy_headers X-Auth-Request-Email X-Auth-Request-User

              @needsLogin status 401
              handle_response @needsLogin {
                redir * ${googleSso.proxyPrefix}/start?rd={scheme}://{host}{uri}
              }
            }
          '';

          # THE FACETED-LISTING THROTTLE, emitted as the FIRST `handle` so it wins over the
          # per-country ones. `handle` blocks at one level are mutually exclusive and evaluated in
          # written order, which is the only reason this reads top-to-bottom while everything else
          # in a Caddyfile is sorted into Caddy's own directive order.
          #
          # The country prefixes come off `pathUpstreams` rather than being spelled again, so the
          # regex covers exactly the mounts this vhost actually has. `(?:...)` and not `(...)`:
          # Caddy names its capture groups, and an unnamed capturing group here would be one more
          # thing that has to stay in step for no benefit. The optional prefix is what makes the
          # same expression cover a root-mounted deployment (kinowo.net's `/{city}/filmy`) and a
          # path-mounted one (`showtimes.cc/us/{city}/movies`).
          throttleBlock = lib.optionalString (v.crawlerThrottle != null) (
            let
              t = v.crawlerThrottle;
              prefixes = lib.concatStringsSep "|" (map (p: lib.removePrefix "/" p) (lib.attrNames v.pathUpstreams));
              prefixGroup = lib.optionalString (prefixes != "") "(?:/(?:${prefixes}))?";
              listings = lib.concatStringsSep "|" t.listingPaths;
              agentLines = lib.concatStringsSep "\n              " (map (a: ''header User-Agent *${a}*'') t.userAgents);
            in ''
              @throttledCrawler {
                ${agentLines}
                path_regexp facetListing ^${prefixGroup}/[^/]+/(?:${listings})/?$
              }
              handle @throttledCrawler {
                header Retry-After "${toString t.retryAfterSeconds}"
                respond "Filtered listings are disallowed by robots.txt on this host. The film pages and sitemap are open." 429
              }
            '');
          # A FIXED CERTIFICATE INSTEAD OF ACME, when the vhost asks for one. Emitted FIRST so it is
          # unmistakable when reading the generated Caddyfile which names are not on Let's Encrypt.
          # Caddy takes an explicit `tls <cert> <key>` as "manage nothing for this site", so the
          # ACME machinery simply does not run for it -- there is no renewal to fail.
          tlsBlock = lib.optionalString (v.originCertificate != null)
            "tls ${v.originCertificate.certFile} ${v.originCertificate.keyFile}";
          # THE SHARE CARDS, OFF DISK. A `route` inside the `handle` because the order inside is
          # the whole rule -- matcher, headers, file, else 404 -- and Caddy would otherwise sort
          # `respond` ahead of `file_server`. `file` in the matcher is what keeps the immutable
          # headers off a 404: a year-long cache of a miss would outlive the card it was waiting
          # for. See `shareCardsDir` for what each answer is for.
          shareCardsBlock = lib.optionalString (v.shareCardsDir != null) ''
            handle /share-cards/* {
              route {
                uri strip_prefix /share-cards
                root * ${v.shareCardsDir}
                @shareCard {
                  path_regexp ^/[a-z]{2}/[A-Za-z0-9_-][A-Za-z0-9._-]*\.jpg$
                  file
                }
                # Immutable only for a VERSIONED URL: the path is the film's one card file, rewritten
                # on every re-render, so a bare request (a crawler guessing the path) gets a short
                # cache -- Cloudflare would otherwise pin its bytes for a year.
                @shareCardVersioned {
                  path_regexp ^/[a-z]{2}/[A-Za-z0-9_-][A-Za-z0-9._-]*\.jpg$
                  file
                  query v=*
                }
                @shareCardBare {
                  path_regexp ^/[a-z]{2}/[A-Za-z0-9_-][A-Za-z0-9._-]*\.jpg$
                  file
                  not query v=*
                }
                header @shareCardVersioned Cache-Control "public, max-age=31536000, immutable"
                header @shareCardBare Cache-Control "public, max-age=300"
                header @shareCard Content-Type image/jpeg
                file_server @shareCard
                # A CITY card the worker has not drawn yet (a city new to the catalog) goes to the
                # app, which redirects to the country's home card: a page names its city card
                # before the first render lands, and a preview of a 404 has no image at all.
                @cityCardMissing {
                  path_regexp cityCard ^/([a-z]{2})/city-[a-z0-9-]+\.jpg$
                  not file
                }
                redir @cityCardMissing /share-card-fallback/{re.cityCard.1} 302
                respond 404
              }
            }
          '';

          # THE UPSTREAM'S OPERATIONAL PATHS ARE NOT PUBLIC, on every vhost that proxies anything.
          # See `privatePaths` above for what and why. Matched at the root AND under every
          # `pathUpstreams` prefix, because a path-mounted app answers both (`/metrics` and
          # `/uk/metrics` reach the same endpoint), and the prefixes are read off the vhost so a new
          # country cannot be onboarded with its metrics published. The first `handle` written, so
          # nothing below -- a country's prefix, the fallback -- can claim the request first.
          proxies = v.upstream != null || v.pathUpstreams != { };
          privatePathsBlock = lib.optionalString proxies (
            let
              mounts = [ "" ] ++ lib.attrNames v.pathUpstreams;
              patterns = lib.concatMap (m: lib.concatMap (p: [ "${m}${p}" "${m}${p}/*" ]) privatePaths) mounts;
            in ''
              @privatePaths path ${lib.concatStringsSep " " patterns}
              handle @privatePaths {
                respond 404
              }
            '');

          # WHAT THE VHOST SERVES ONCE THE DOOR HAS BEEN ANSWERED. The fallback is wrapped in a
          # `handle` whenever another `handle` sits beside it: bare, a `redir` fallback (the www.
          # vhosts) sorts AHEAD of every `handle` in Caddy's directive order and would redirect the
          # share cards too -- and a bare `reverse_proxy` beside the private-path 404 would leave its
          # precedence to that same sort rather than writing it down.
          body = ''
            ${v.extraConfig}
            ${privatePathsBlock}
            ${throttleBlock}
            ${if v.pathUpstreams == { } && v.shareCardsDir == null && !proxies
              then fallback
              else ''
                ${shareCardsBlock}
                ${pathBlocks}
                handle {
                  ${fallback}
                }
              ''}
          '';

          # `route` ONLY WHEN GOOGLE IS IN FRONT, and the asymmetry is deliberate rather than
          # untidy. Caddy sorts directives into its own canonical order, which is what lets the
          # rest of this module write a `redir` after a `reverse_proxy` and still have it win --
          # several vhosts rely on that. The Google case is the one place where the order MUST be
          # the written one, because `/oauth2/*` has to be claimed before the check that would
          # send it to `/oauth2/*`. Wrapping only that case keeps the existing behaviour of every
          # other vhost exactly as it was.
          served = if v.requireGoogleLogin then ''
            route {
              ${googleLoginBlock}
              ${body}
            }
          '' else body;
        in {
        extraConfig = ''
          ${tlsBlock}
          ${served}

          # HSTS. One year, so a returning visitor's first request can't be downgraded to http on a
          # hostile network -- but no preload and no includeSubDomains. Preload is a one-way door
          # (removal takes months and ships with the browser), and includeSubDomains would impose
          # HTTPS-only on every future name under these domains, including ones that do not exist
          # yet. test_public_proxy.sh pins the value.
          header Strict-Transport-Security "max-age=31536000"
        '';
      }) cfg.vhosts;
    };

    # 80 AND 443, AND 80 IS NOT OPTIONAL. ACME's HTTP-01 challenge is served on 80, so closing it
    # does not harden anything -- it just makes every certificate fail to renew, silently, sixty
    # days later. Caddy redirects 80 to 443 for everything that is not a challenge.
    networking.firewall.allowedTCPPorts = [ 80 443 ];

    # CADDY RELOADS RATHER THAN RESTARTS, on every host that serves a public vhost -- so it is set
    # here, in the role, not host by host. It used to be a line in monitoring-1 alone, and its absence
    # on k3s-worker-1 stranded the one-year HSTS change there on 2026-09-23 (test_public_proxy.sh
    # now checks every proxy host).
    #
    # `caddy.service` reports `CanReload=yes` with an `ExecReload` of `caddy reload --force`, so a
    # vhost added or changed is picked up without dropping a connection -- including the TLS
    # session somebody is reading Grafana over at that moment.
    #
    # WITHOUT IT THE APPLIER REFUSES THE WHOLE CLOSURE, SILENTLY: any vhost edit changes this unit,
    # and every unrelated change staged for that machine sits unapplied with nothing saying why.
    #
    # THE SENTENCE WRITTEN OUT: a graceful config reload of the reverse proxy at an arbitrary
    # moment is a cost this host accepts -- it drops no connection and no request. A RESTART is
    # deliberately NOT accepted and stays refused, so if the Caddy package itself changes and
    # switch-to-configuration wants a bounce, a person takes that brief 502 knowingly.
    fleet.autoApply.reloadableUnits = [ "caddy.service" ];
  };
}
