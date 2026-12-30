# monitoring-1: the public HTTPS front (fleet.publicProxy), split out of default.nix by concept.
{ config, ... }:
{
  # PUBLIC HTTPS FOR THE THREE THINGS A PERSON OPENS IN A BROWSER, and since 2026-09-07 ONE DOOR IN
  # FRONT OF ALL OF THEM. Every published name below carries `requireGoogleLogin`, so the proxy --
  # not the application behind it -- is what decides whether a request belongs to somebody.
  #
  # THAT WAS NOT ALWAYS THE RULE, and the older comments here argued the opposite: that the proxy
  # adds TLS and a name, and a service authenticating its own users needs no door. Grafana's own
  # login was a shared password, Headlamp's was Google OIDC, VictoriaLogs had none at all -- three
  # answers to one question, each revoked in a different place. They are one answer now:
  # `fleet.googleSso.allowedEmails` above, enforced at `auth.kinowo.net`.
  #
  # WHAT THE DOOR DOES NOT DO is decide what a person may then SEE. That still differs per service
  # and cannot be unified away: Grafana takes the forwarded email as a per-user account, Headlamp
  # answers everyone with one read-only ServiceAccount, and VictoriaLogs has no notion of a user, so
  # its bound is the `/select`-only path list. See roles/public-proxy.nix for why nothing else here
  # is published at all.
  # Read by Caddy per request (`{file.<path>}`), so only caddy may read it; a rotated value needs no reload.
  sops.secrets."agentctl-vl/token" = { owner = "caddy"; mode = "0400"; };

  fleet.publicProxy = {
    enable = true;
    acmeEmail = "pawel@bitcashier.io";
    vhosts = {
      # A NAME THIS PROJECT OWNS, at last. The sslip.io spelling below was only ever a stand-in for
      # not having a domain (see roles/public-proxy.nix), and it carried a real cost: sslip.io is a
      # SHARED registered domain, so Let's Encrypt's per-domain rate limit is consumed by everyone
      # using it and an issuance here could fail for reasons that have nothing to do with this fleet.
      "grafana.kinowo.net" = {
        upstream = "10.20.0.11:3000";
        # A switch that changes a dashboard restarts Grafana (12-18 s): hold requests, not 502.
        upstreamRestartGrace = "30s";
        # Grafana authenticates its own users and could stand behind a proxy that only does TLS --
        # but its login is a shared password too, and this one asks WHO rather than WHAT.
        requireGoogleLogin = true;
        # CI's deploy-marker job carries a Grafana service-account Bearer token, not a Google
        # session -- `forward_auth` would only ever send it to `/oauth2/start` and the annotation
        # would never post (found 2026-09-15: it did exactly that, silently, for weeks). Grafana's
        # own token check is the real gate on this path; this only removes the SSO hop CI cannot
        # complete. See `ssoExemptRequests` in roles/public-proxy.nix.
        ssoExemptRequests = [{ method = "POST"; path = "/api/annotations"; }];
        # CI's convergence timings (scripts/ci/convergence_timings.py), as OTLP metrics into
        # Prometheus. Prometheus has no auth of its own, so Grafana vouches for the same
        # service-account token first; Prometheus is never published otherwise.
        #
        # AND ONE READ, for CI's gitops self-merge (scripts/ci/gitops_self_merge.py, 2026-12-30): an
        # INSTANT query only, so it can ask kube-state-metrics what is running after an image-pin merge.
        # `path` matches exactly, so query_range, series, the admin API and every other /ci/prom/* path
        # fall through to the Google door. The token is a separate Grafana Viewer service account.
        tokenGatedRequests = [
          {
            method = "POST";
            path = "/ci/otlp/v1/metrics";
            upstream = "10.20.0.11:9090";
            upstreamPath = "/api/v1/otlp/v1/metrics";
            authUri = "/api/org";
          }
          {
            method = "GET";
            path = "/ci/prom/api/v1/query";
            upstream = "10.20.0.11:9090";
            upstreamPath = "/api/v1/query";
            authUri = "/api/org";
          }
        ];
      };

      # THE SIGN-IN ITSELF, and the only redirect URI registered with Google. It carries no login
      # of its own for the obvious reason: it is what a person is sent to in order to GET one.
      "auth.kinowo.net".upstream = config.fleet.googleSso.listenAddress;

      # THE KUBERNETES UI, and as of 2026-09-07 the vhost where this door stopped being belt-and-
      # braces and became the ONLY thing holding the line. Headlamp used to do its own Google OIDC
      # and hand the person's token to the API server, which made it a Kubernetes subject with
      # read-only RBAC of its own; that was removed in favour of one sign-in for the fleet, so the
      # backend now answers every request with a single ServiceAccount
      # (`-unsafe-use-service-account-token`, movies-gitops/headlamp/deployment.yaml).
      #
      # ⚠️ SO `requireGoogleLogin` HERE IS LOAD-BEARING IN A WAY THE OTHER TWO ARE NOT. Delete it
      # and Headlamp is not merely public -- it serves the whole read-only cluster view to anyone
      # who asks, with no second gate anywhere behind it. Grafana would still demand a login and
      # VictoriaLogs would still only expose `/select`; this one has nothing left underneath.
      #
      # ⚠️ AND IT ONLY GUARDS THE PUBLIC PATH. The upstream is a ClusterIP with no NetworkPolicy in
      # front of it, so any pod k3s schedules can reach Headlamp directly and read the cluster
      # without passing this door at all. That is the accepted cost of the unification, recorded
      # rather than discovered: docs/headlamp-serviceaccount-subject.md in the app repo measures it.
      #
      # THE UPSTREAM IS A CLUSTER SERVICE, not a host port. This machine is a k3s node, so
      # kube-proxy makes the ClusterIP routable from the host and Headlamp needs no NodePort
      # on every node's interfaces. The address is PINNED in
      # movies-gitops/headlamp/deployment.yaml precisely so this line can name it.
      "headlamp.kinowo.net" = {
        upstream = "10.43.165.84:80";
        requireGoogleLogin = true;
      };

      # THE FOURTH ADMIN SURFACE BEHIND THE DOOR, added 2026-09-19. Alertmanager used to be grouped
      # with Prometheus and the k3s apiserver as one of the things this fleet keeps off the public
      # proxy entirely (see roles/public-proxy.nix's header) -- reached only by
      # `ssh -N -L 9093:10.20.0.11:9093`. That kept it private but broke the one thing an alert
      # NOTIFICATION needs: a link a person can click from wherever they read the email, which is
      # rarely a laptop with that tunnel open. Grafana settled this same question the other way
      # already -- it is a comparable admin surface (dashboards, alert rules, its own silence-
      # adjacent actions) and has sat behind this exact door since 2026-09-07 with no incident -- so
      # Alertmanager gets the same answer rather than a bespoke one.
      #
      # FULL ACCESS, NOT A READ-ONLY PATH LIST. Unlike `logs.kinowo.net`, the reason to click this
      # link IS to silence or inspect an alert -- an admin action, not a read -- so there is no
      # `pathUpstreams` restriction here, the same as `grafana.kinowo.net` above.
      "alertmanager.kinowo.net" = {
        upstream = "10.20.0.11:9093";
        requireGoogleLogin = true;
      };

      # THE FLEET'S LOGS, IN A BROWSER. VictoriaLogs has no authentication of its own
      # (roles/victoria-logs.nix says so at length, and until this vhost the bind address was the
      # whole of its access control), so the proxy supplies the login and publishes ONLY `/select`,
      # which is vmui and the LogsQL query API.
      # `/delete`, `/internal`, `/metrics` and the flags page answer 404 here, and so does `/insert`
      # to a signed-in person: the login guards a surface that can read logs, not one that can write
      # or erase them. The one write is the bearer-token door below (POST /insert/jsonline only).
      #
      # The Grafana datasource is unchanged and still the everyday path; this is for VictoriaLogs'
      # own UI -- its query builder, field stats and hit histograms -- without an ssh tunnel.
      "logs.kinowo.net" = {
        # WAS A SHARED PASSWORD, until 2026-09-07. `basicAuth` answered "does this request know the
        # string", which says nothing about who used it, cannot be withdrawn from one person, and
        # never expires. Google answers "is this Paweł's account" -- revocable, second-factored,
        # and logged somewhere other than here.
        requireGoogleLogin = true;
        pathUpstreams."/select" =
          "${config.fleet.victoriaLogs.listenAddress}:${toString config.fleet.victoriaLogs.port}";
        # THE ONE WRITE DOOR, for agentctl's shipper (2026-12-04, owner's option 2): POST /insert/jsonline
        # behind a static bearer token, nothing else. Before it, agentctl posted only through an already-open
        # ssh ControlMaster (every fresh ssh is a Touch ID prompt, so none was ever opened by a tool), shipping
        # stopped whenever no master was up, and 3,176 events sat unshipped on 2026-12-03. The token is the
        # vault's AGENTCTL_VL_TOKEN (movies) and this host's sops `agentctl-vl/token`; the same holder can
        # insert log lines and can neither read nor delete any (`/select` still asks Google, `/delete` is
        # unpublished). Caps: 8 MB a request (a 1000-event batch is ~300 KB) and 4 concurrent inserts.
        bearerGatedRequests = [{
          method = "POST";
          path = "/insert/jsonline";
          upstream = "${config.fleet.victoriaLogs.listenAddress}:${toString config.fleet.victoriaLogs.port}";
          tokenFile = config.sops.secrets."agentctl-vl/token".path;
        }];
        # The store's own `/` is a bare index of links, most of them to paths this vhost 404s.
        extraConfig = "redir / /select/vmui/";
      };

      # GITHUB'S PUSH WEBHOOK FOR movies-gitops, into Flux's notification-controller Receiver
      # (movies-gitops image-automation/receiver.yaml), so a gitops commit reconciles at once instead
      # of at the `movies` GitRepository's next 5-minute poll (2026-11-17, owner's "2a").
      # NO GOOGLE LOGIN, because GitHub has no browser session -- and none is needed: `/hook/*` is
      # all this vhost publishes (no `upstream`, so everything else is a 404), the path's digest is
      # derived from the webhook token, and the `github` receiver rejects any request whose
      # X-Hub-Signature-256 HMAC that token did not sign. A forged request that got past both could
      # only make Flux fetch main early.
      # THE UPSTREAM IS A PINNED ClusterIP (Service `webhook-receiver-pinned`), reached through this
      # host's kube-proxy like `headlamp.kinowo.net` above; deploy.FluxWebhookReceiverSpec keeps the
      # two files agreeing.
      "flux.kinowo.net" = {
        pathUpstreams."/hook" = "10.43.92.92:80";
      };

      # THE sslip.io NAME IS GONE, and the move to fsn1 is what settled it rather than a change of
      # mind. `grafana.2-28-52-210.sslip.io` RESOLVES ITS OWN IP OUT OF ITS OWN LABEL -- that is what
      # sslip.io is -- so the address it names is 2.28.52.210, a primary IP that could not follow
      # this host to Falkenstein (Hetzner primary IPs are location-scoped) and was released with the
      # nbg1 machine. Kept as a vhost it would not have degraded quietly: the name would still
      # resolve, to an address this fleet no longer holds, and Caddy would fail the HTTP-01 renewal
      # roughly sixty days later against a domain whose Let's Encrypt rate limit is shared with
      # everyone else using sslip.io. grafana.kinowo.net is the name now, and it is the one the
      # alert notifications have carried since roles/grafana.nix's rootUrl moved to it.
    };
  };
}
