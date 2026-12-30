#!/usr/bin/env bash
# THE CRAWLER THROTTLE, ASKED WHAT IT ACTUALLY ANSWERS.
#
# `nix eval` (bin/check) proves the module evaluates and the host would build. It cannot tell you
# that the matcher matches the right requests, and this rule has four ways to be quietly wrong, all
# of which read as a working config:
#
#   1. It could throttle the FILM PAGES. `/{city}/movie/{slug}` is one character from
#      `/{city}/movies` and is the content we want crawled. A regex missing its `$` takes both.
#   2. It could throttle A HUMAN. The listings are a real UI the app serves to people; only the
#      user-agent separates them from the crawler.
#   3. It could throttle THE SHARE-PREVIEW AGENT. `facebookexternalhit` is a different Meta agent
#      on different paths, and breaking it breaks every Facebook/WhatsApp link card.
#   4. It could MISS A COUNTRY. The prefixes are derived from `pathUpstreams`, so this pins that
#      derivation rather than trusting it.
#
# So it renders the real vhost config out of the real host definition, runs THE REAL CADDY against
# it, and makes the requests. The upstreams (127.0.0.1:3091x NodePorts) do not exist on a laptop,
# so anything that reaches `reverse_proxy` answers 502 -- which is exactly the signal wanted: 502
# means "passed the throttle and went to the app", 429 means "the throttle took it".
#
# THE SAME TRICK COVERS logs.kinowo.net ON monitoring-1, whose rule has its own quiet failures:
# the login could be missing (a reload with an unreadable hash file does not fail, it just lets
# nobody in -- or, worse, a directive order change lets everybody in), or the vhost could publish
# more of VictoriaLogs than `/select` -- and `/insert`, `/delete` are one prefix away. 502 again
# means "authenticated and proxied"; 401 and 404 are the two answers the rule exists to give.
set -uo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
infra="$(cd "$here/.." && pwd)"
port=8899
failed=0

nix_flags=(--extra-experimental-features 'nix-command flakes')
if ! command -v nix >/dev/null 2>&1; then
  echo "  FAILED nix is not on PATH, so the public proxy was not checked."
  exit 1
fi

# `type -P` and NOT `command -v`, which also finds shell FUNCTIONS -- so the obvious spelling of
# this helper reports itself as already on PATH and then fails to exec.
#
# THE BINARY IS RESOLVED NOW, NOT WHEN THE SERVER IS STARTED. `nix shell` evaluates before it
# execs, and on a cold store that is slow -- so a `caddy_cmd` with nix still in it would spend the
# readiness window below fetching rather than listening, and every case in this file would then
# answer 000 with an EMPTY caddy.log, because nothing had got as far as writing one. That is a
# green laptop and a red CI, and it is what happened on 2026-09-07.
if caddy_bin="$(type -P caddy)"; then :
else
  echo "==> fetching caddy (not on PATH)"
  caddy_bin="$(nix "${nix_flags[@]}" build --no-link --print-out-paths 'nixpkgs#caddy' 2>/dev/null)/bin/caddy"
fi
if [ ! -x "$caddy_bin" ]; then
  echo "  FAILED could not find a caddy binary to run"; exit 1
fi
caddy_cmd=("$caddy_bin")

work="$(mktemp -d)"
trap 'kill %1 2>/dev/null; wait 2>/dev/null; rm -rf "$work"' EXIT

# EVERY HOST THAT SERVES A PUBLIC VHOST MUST LET AUTO-APPLY RELOAD CADDY. Without it any vhost edit
# changes caddy.service, and the applier refuses the WHOLE closure silently -- which is how the
# one-year HSTS change sat unapplied on k3s-worker-1 on 2026-09-23.
echo "==> auto-apply may reload caddy on every public-proxy host"
for host in k3s-worker-1 monitoring-1; do
  units="$(nix "${nix_flags[@]}" eval --json "$infra/nix#nixosConfigurations.$host.config.fleet.autoApply.reloadableUnits" 2>/dev/null)"
  case "$units" in
    *'"caddy.service"'*) echo "  ok  $host may reload caddy.service" ;;
    *) echo "  FAILED $host's reloadableUnits ($units) lacks caddy.service, so every vhost change is refused"; failed=1 ;;
  esac
done

echo "==> rendering showtimes.cc's vhost out of k3s-worker-1"
vhost="$(nix "${nix_flags[@]}" eval --raw \
  "$infra/nix#nixosConfigurations.k3s-worker-1.config.services.caddy.virtualHosts.\"showtimes.cc\".extraConfig" 2>"$work/eval.err")"
if [ -z "$vhost" ]; then
  echo "  FAILED could not evaluate the vhost:"; sed 's/^/    /' "$work/eval.err" | tail -5; exit 1
fi

# THE FIXED CERTIFICATE IS ASSERTED, THEN REMOVED BEFORE SERVING.
#
# Names reached only through Cloudflare pin their own certificate
# (fleet.publicProxy.*.originCertificate). Its cert is in the nix store and its key under
# /run/secrets, so Caddy here could not load either -- and a `tls` directive inside this
# `:port { }` block would also turn the listener HTTPS, which every plain-http assertion below
# would then fail against. Both failure modes look identical from the outside: 000.
#
# So the line is checked for and then dropped. That keeps this file about what it says it is about
# -- which requests match the throttle -- while still failing if the option silently stops emitting
# anything. Whether the right certificate is SERVED is a property of the deployed host: `nix eval`
# in bin/check proves the closure builds, and a bad path fails loudly at caddy start on the switch.
case "$vhost" in
  *"tls "*) echo "  ok  the vhost pins its own certificate" ;;
  *)        echo "  FAILED expected an originCertificate tls line in showtimes.cc's vhost"; failed=1 ;;
esac
vhost="$(printf '%s\n' "$vhost" | grep -v '^[[:space:]]*tls[[:space:]]')"

# THE SHARE CARDS ARE SERVED OFF A HOST DIRECTORY, so the rendered path is swapped for a scratch one
# holding fixtures. Read off the config rather than spelled here, so a moved directory is followed.
# And EVERY vhost on the product host must serve them, the redirecting www. names included, because
# og:image carries whichever host the page was reached on. filmowo.kinowo.net is NOT a kinowo product
# vhost -- a separate app sharing the node -- so it is left out, and so is registry.kinowo.net, the
# image registry on the same node (nix/modules/roles/registry.nix), which has no pages to share.
echo "==> every product vhost serves the share cards"
share_dirs="$(nix "${nix_flags[@]}" eval --json "$infra/nix#nixosConfigurations.k3s-worker-1.config.fleet.publicProxy.vhosts" \
  --apply 'vs: builtins.mapAttrs (_: v: v.shareCardsDir) (builtins.removeAttrs vs [ "filmowo.kinowo.net" "registry.kinowo.net" ])' 2>"$work/eval.err")"
share_dir="$(printf '%s' "$share_dirs" | python3 -c 'import json,sys; print(json.load(sys.stdin)["showtimes.cc"] or "")')"
missing="$(printf '%s' "$share_dirs" | python3 -c 'import json,sys; d=json.load(sys.stdin); print(" ".join(sorted(k for k,v in d.items() if v != d["showtimes.cc"] or not v)))')"
if [ -n "$share_dir" ] && [ -z "$missing" ]; then echo "  ok  all of $(printf '%s' "$share_dirs" | python3 -c 'import json,sys; print(", ".join(sorted(json.load(sys.stdin))))') serve $share_dir"
else echo "  FAILED share cards are not served on: ${missing:-every vhost} ($share_dirs)"; failed=1; fi
cards="$work/share-cards"
vhost="${vhost//$share_dir/$cards}"

echo "==> rendering www.showtimes.cc's vhost out of k3s-worker-1"
www_port=8897
www_vhost="$(nix "${nix_flags[@]}" eval --raw \
  "$infra/nix#nixosConfigurations.k3s-worker-1.config.services.caddy.virtualHosts.\"www.showtimes.cc\".extraConfig" 2>"$work/eval.err")"
if [ -z "$www_vhost" ]; then
  echo "  FAILED could not evaluate the vhost:"; sed 's/^/    /' "$work/eval.err" | tail -5; exit 1
fi
www_vhost="$(printf '%s\n' "$www_vhost" | grep -v '^[[:space:]]*tls[[:space:]]')"
www_vhost="${www_vhost//$share_dir/$cards}"

# THE FIXTURES: two real cards, and one of everything that sits beside them and must NOT be served --
# a card still being written, the worker's poster cache, a dot-file, a file one level too shallow,
# and a "secret" OUTSIDE the root for the traversal cases to aim at.
mkdir -p "$cards/pl/.posters" "$cards/pl/.base" "$cards/uk"
printf 'CARD-PL' > "$cards/pl/f0123456789abcd.jpg"
printf 'CARD-UK' > "$cards/uk/h0123456789abcdef0123.jpg"
printf 'CITY-PL' > "$cards/pl/city-poznan.jpg"
printf 'PARTIAL' > "$cards/pl/f3.jpg.k3sworker1-7-deadbeef.tmp"
printf 'POSTER'  > "$cards/pl/.posters/f0123456789abcd.jpg"
printf 'BASE'    > "$cards/pl/.base/f0123456789abcd.jpg"
printf 'HIDDEN'  > "$cards/pl/.hidden.jpg"
printf 'SHALLOW' > "$cards/shallow.jpg"
printf 'SECRET'  > "$work/secret.jpg"

# FILMOWO is a different product on the same node: its vhost must reach ITS NodePort and present the
# *.kinowo.net origin certificate (Cloudflare Full-strict refuses anything else).
echo "==> rendering filmowo.kinowo.net's vhost out of k3s-worker-1"
filmowo_vhost="$(nix "${nix_flags[@]}" eval --raw \
  "$infra/nix#nixosConfigurations.k3s-worker-1.config.services.caddy.virtualHosts.\"filmowo.kinowo.net\".extraConfig" 2>"$work/eval.err")"
case "$filmowo_vhost" in
  *"reverse_proxy 127.0.0.1:30920"*) echo "  ok     filmowo.kinowo.net proxies to filmowo's NodePort" ;;
  *) echo "  FAILED filmowo.kinowo.net does not proxy to 127.0.0.1:30920:"; sed 's/^/    /' "$work/eval.err" | tail -5; failed=1 ;;
esac
case "$filmowo_vhost" in
  *"tls "*"kinowo.net.crt"*) echo "  ok     filmowo.kinowo.net presents the kinowo.net origin certificate" ;;
  *) echo "  FAILED expected the kinowo.net originCertificate tls line in filmowo.kinowo.net's vhost"; failed=1 ;;
esac

# SERVED TOO, not only string-checked: it is the one vhost whose upstream is a BARE `reverse_proxy`
# (no share cards, no prefixes), so it is the shape where the private-path 404 below has to win
# over a directive Caddy would otherwise sort however it likes.
filmowo_port=8896
filmowo_vhost="$(printf '%s\n' "$filmowo_vhost" | grep -v '^[[:space:]]*tls[[:space:]]')"

# EVERY VHOST THAT PROXIES AN APP CARRIES THE PRIVATE-PATH RULE, on both public-proxy hosts. Asked of
# the evaluated config rather than of a list spelled here, so a vhost added later is covered by
# construction. Redirect-only vhosts proxy nothing and are left out.
echo "==> every proxying vhost hides the apps' operational paths"
for host in k3s-worker-1 monitoring-1; do
  unguarded="$(nix "${nix_flags[@]}" eval --json "$infra/nix#nixosConfigurations.$host.config" \
    --apply 'c: builtins.filter (n: let v = c.fleet.publicProxy.vhosts.${n}; in (v.upstream != null || v.pathUpstreams != { }) && builtins.match ".*@privatePaths.*respond 404.*" (builtins.replaceStrings ["\n"] [" "] c.services.caddy.virtualHosts.${n}.extraConfig) == null) (builtins.attrNames c.fleet.publicProxy.vhosts)' 2>"$work/eval.err")"
  if [ "$unguarded" = "[]" ]; then echo "  ok  every proxying vhost on $host 404s the private paths"
  else echo "  FAILED proxying vhosts on $host without the private-path 404: ${unguarded:-$(tail -3 "$work/eval.err")}"; failed=1; fi
done

echo "==> rendering logs.kinowo.net's vhost out of monitoring-1"
logs_port=8898
vl_stub_port=4184
logs_vhost="$(nix "${nix_flags[@]}" eval --raw \
  "$infra/nix#nixosConfigurations.monitoring-1.config.services.caddy.virtualHosts.\"logs.kinowo.net\".extraConfig" 2>"$work/eval.err")"
if [ -z "$logs_vhost" ]; then
  echo "  FAILED could not evaluate the vhost:"; sed 's/^/    /' "$work/eval.err" | tail -5; exit 1
fi

# THE WRITE DOOR: the rendered vhost reads its bearer token from `{file.<sops path>}`. The path is
# asserted (so a change that stops naming a token file fails here), then pointed at a scratch file
# holding a known token, and the store behind it is a stub that answers only the insert path.
ingest_token="test-token-$$"
ingest_token_file="$work/agentctl-vl-token"
printf '%s' "$ingest_token" > "$ingest_token_file"
case "$logs_vhost" in
  *"{file./run/secrets/agentctl-vl/token}"*) echo "  ok  the insert door reads its token from the sops secret, not from the config" ;;
  *) echo "  FAILED logs.kinowo.net names no {file./run/secrets/agentctl-vl/token} bearer check"; failed=1 ;;
esac
case "$logs_vhost" in
  *"$ingest_token"*) echo "  FAILED the token is in the rendered config"; failed=1 ;;
  *) echo "  ok  ...and the rendered config holds no token value" ;;
esac
logs_vhost="${logs_vhost//\{file.\/run\/secrets\/agentctl-vl\/token\}/\{file.$ingest_token_file\}}"
logs_vhost="${logs_vhost//10.20.0.11:9428/127.0.0.1:$vl_stub_port}"
vl_stub_site='
handle /insert/jsonline {
  respond "INSERTED" 200
}
respond 502
'

# grafana.kinowo.net, FOR ITS TWO DOORS THAT ARE NOT GOOGLE'S: the deploy marker's exempt
# `/api/annotations`, and CI's token-gated metrics path into Prometheus. Grafana and Prometheus are
# replaced by stub sites below (the private addresses do not exist on a laptop), which is what lets
# this ask whether the TOKEN is what admits a request -- and whether a forged sign-in header is not.
echo "==> rendering grafana.kinowo.net's vhost out of monitoring-1"
grafana_port=8895
grafana_stub_port=4181
prometheus_stub_port=4182
grafana_vhost="$(nix "${nix_flags[@]}" eval --raw \
  "$infra/nix#nixosConfigurations.monitoring-1.config.services.caddy.virtualHosts.\"grafana.kinowo.net\".extraConfig" 2>"$work/eval.err")"
if [ -z "$grafana_vhost" ]; then
  echo "  FAILED could not evaluate the vhost:"; sed 's/^/    /' "$work/eval.err" | tail -5; exit 1
fi
grafana_vhost="$(printf '%s\n' "$grafana_vhost" | grep -v '^[[:space:]]*tls[[:space:]]')"
# THE SAME VHOST AGAIN, its Grafana on a port nothing listens on until the request is in flight:
# a switch restarts grafana.service whenever a dashboard changes (12-18 s to listen again), and
# before the vhost waited for it every request in that window was a 502 and an ERROR line
# (2026-11-02 18:04, 11-05 16:59, 11-11 12:41).
grafana_late_port=8894
grafana_late_stub_port=4183
grafana_late_vhost="${grafana_vhost//10.20.0.11:3000/127.0.0.1:$grafana_late_stub_port}"
grafana_late_vhost="${grafana_late_vhost//10.20.0.11:9090/127.0.0.1:$prometheus_stub_port}"
grafana_vhost="${grafana_vhost//10.20.0.11:3000/127.0.0.1:$grafana_stub_port}"
grafana_vhost="${grafana_vhost//10.20.0.11:9090/127.0.0.1:$prometheus_stub_port}"

# THE DOOR IS GOOGLE'S, NOT A SHARED PASSWORD. Asserted on the rendered vhost so that a change
# which quietly drops the check -- or reverts it to `basic_auth` -- fails here rather than being
# noticed by nobody.
case "$logs_vhost" in
  *"forward_auth"*) echo "  ok  the vhost asks a sign-in proxy who the visitor is" ;;
  *) echo "  FAILED expected a forward_auth in logs.kinowo.net's vhost"; failed=1 ;;
esac
case "$logs_vhost" in
  *"basic_auth"*) echo "  FAILED logs.kinowo.net still carries a shared password"; failed=1 ;;
  *) echo "  ok  ...and no shared password is left beside it" ;;
esac

# THE STAND-IN FOR oauth2-proxy, AS A SITE IN THE SAME FILE RATHER THAN A SECOND PROCESS.
#
# It plays both halves of what `forward_auth` consumes: 202 when the request carries
# `X-Test-Session`, 401 when it does not.
#
# ONE PROCESS, because a second server here first appeared as a CI-only failure where EVERY case in
# this file answered 000 -- the throttle ones included, which have nothing to do with the login --
# with an empty `caddy.log`, i.e. nothing had started. The precise mechanism was never pinned down:
# it did not reproduce on a laptop even with caddy off PATH, which points at the cold nix store a
# runner has and a warm one not being the same thing at all. So this does not rely on having
# diagnosed it. There is one server, its binary is resolved before the clock starts (see the top of
# the file), and if it is not listening the run says SO rather than blaming twenty-five rules.
stub_port=4180
stub_site='
handle /oauth2/auth {
  @signedIn header X-Test-Session yes
  handle @signedIn {
    respond 202
  }
  respond 401
}
handle /oauth2/* {
  respond "OAUTH2PROXY-PAGE" 200
}
'

# GRAFANA, as far as these two doors ask it: `/api/org` vouches for the CI token -- and, like the
# real `auth.proxy`, for anybody whose request carries `X-Auth-Request-Email`, which is exactly the
# header the proxy must strip. `/api/annotations` says which of the two let the request in.
grafana_stub_site='
route /api/org {
  @token header Authorization "Bearer ci-token"
  respond @token 200
  @proxyUser header X-Auth-Request-Email *
  respond @proxyUser 200
  respond 401
}
route /api/annotations {
  @proxyUser header X-Auth-Request-Email *
  respond @proxyUser "SIGNED-IN-BY-HEADER" 200
  respond "ANNOTATION" 200
}
'
prometheus_stub_site='
respond /api/v1/otlp/v1/metrics "PROMETHEUS-OTLP" 200
respond /api/v1/query "PROMETHEUS-QUERY q={http.request.uri.query.query}" 200
respond /api/v1/query_range "PROMETHEUS-RANGE" 200
respond 404
'

# `auto_https off` and a plain port, because the rule under test is about matching, not TLS -- and
# a test that had to obtain a certificate could not run offline.
{ echo "{ auto_https off"; echo "  admin off"; echo "}"
  echo ":$port {"; echo "$vhost"; echo "}"
  echo ":$logs_port {"; echo "$logs_vhost"; echo "}"
  echo ":$www_port {"; echo "$www_vhost"; echo "}"
  echo ":$filmowo_port {"; echo "$filmowo_vhost"; echo "}"
  echo ":$grafana_port {"; echo "$grafana_vhost"; echo "}"
  echo ":$grafana_stub_port {"; echo "$grafana_stub_site"; echo "}"
  echo ":$grafana_late_port {"; echo "$grafana_late_vhost"; echo "}"
  echo ":$prometheus_stub_port {"; echo "$prometheus_stub_site"; echo "}"
  echo ":$vl_stub_port {"; echo "$vl_stub_site"; echo "}"
  echo ":$stub_port {"; echo "$stub_site"; echo "}"; } > "$work/Caddyfile"

"${caddy_cmd[@]}" run --config "$work/Caddyfile" --adapter caddyfile >"$work/caddy.log" 2>&1 &
# AND IF IT NEVER COMES UP, SAY THAT AND STOP. Without this the run continues into every case in
# the file, each reporting `000`, and the output then describes twenty-five broken rules rather
# than one server that is not listening -- which is slower to read and much slower to believe. The
# window is generous because it costs nothing when the server is healthy: the loop exits on the
# first successful connection.
serving=0
for _ in $(seq 1 150); do
  if curl -s -o /dev/null "http://127.0.0.1:$port/"; then serving=1; break; fi
  sleep 0.2
done
if [ "$serving" != 1 ]; then
  echo "  FAILED caddy never listened on 127.0.0.1:$port, so nothing below was actually tested."
  echo "         caddy log:"; sed 's/^/           /' "$work/caddy.log" | tail -20
  echo "         config:";    sed 's/^/           /' "$work/Caddyfile" | head -20
  exit 1
fi

META='Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/145.0.0.0 Safari/537.36 (compatible; meta-externalagent/1.1 (+https://developers.facebook.com/docs/sharing/webmasters/crawler))'
PREVIEW='facebookexternalhit/1.1 (+http://www.facebook.com/externalhit_uatext.php)'
HUMAN='Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/18.0 Safari/605.1.15'

check() { # <expected status> <user agent> <path> <what it proves>
  local want="$1" ua="$2" path="$3" why="$4" got
  got="$(curl -s -o /dev/null -w '%{http_code}' -A "$ua" "http://127.0.0.1:$port$path")"
  if [ "$got" = "$want" ]; then printf '  ok  %s\n' "$why"
  else printf '  FAILED %s\n         %s -> %s, wanted %s\n' "$why" "$path" "$got" "$want"; failed=1; fi
}

echo "==> what the throttle answers"
check 429 "$META"    "/us/florence/movies?cast=Tom+Hanks" "the crawler is throttled on a US faceted listing"
check 429 "$META"    "/uk/london/movies"                  "...on every mounted country, not just the one we caught it on"
check 429 "$META"    "/de/berlin/movies"                  "...including Germany"
check 429 "$META"    "/es/madrid/movies"                  "...including Spain"
check 429 "$META"    "/poznan/filmy"                      "...and the Polish spelling on a root-mounted deployment"
check 502 "$META"    "/us/florence/movie/some-film"       "the FILM PAGE is one character away and must reach the app"
check 502 "$META"    "/us/florence/"                      "the city listing itself is content, not a facet"
check 502 "$META"    "/us/sitemap.xml"                    "the crawl map stays open"
check 502 "$HUMAN"   "/us/florence/movies?cast=Tom+Hanks" "a PERSON using the filter UI is never throttled"
check 502 "$PREVIEW" "/us/florence/movies"                "the share-preview agent is a different agent and stays open"

# THE SHARE CARDS, SERVED OFF DISK. Each case is a way the route could be quietly wrong: headers
# missing (a card re-fetched on every share), a 404 cached for a year, a half-written `.tmp` or the
# poster cache published, a directory listed, a path escaping the root, or the prefix shadowed by a
# country mount. `--path-as-is` so curl sends the traversal paths unnormalised.
card() { # <expected status> <port> <path> <what it proves> [<expected body>]
  local want="$1" p="$2" path="$3" why="$4" body="${5:-}" got
  got="$(curl -s --path-as-is -o "$work/card.body" -w '%{http_code}' -A "$HUMAN" "http://127.0.0.1:$p$path")"
  if [ "$got" = "$want" ] && { [ -z "$body" ] || [ "$(cat "$work/card.body")" = "$body" ]; }; then printf '  ok  %s\n' "$why"
  else printf '  FAILED %s\n         %s -> %s "%s", wanted %s %s\n' "$why" "$path" "$got" "$(head -c 40 "$work/card.body")" "$want" "$body"; failed=1; fi
  if grep -q SECRET "$work/card.body"; then printf '  FAILED %s escaped the share-card root\n' "$path"; failed=1; fi
}
header_of() { # <port> <path> <header>
  curl -s --path-as-is -o /dev/null -D - -A "$HUMAN" "http://127.0.0.1:$1$2" | tr -d '\r' | awk -F': ' -v h="$3" 'tolower($1)==tolower(h){print $2}'
}
echo "==> the share cards, off disk"
card 200 "$port" "/share-cards/pl/f0123456789abcd.jpg" "a card that exists is served" CARD-PL
card 200 "$port" "/share-cards/uk/h0123456789abcdef0123.jpg" "...for a path-mounted country too: /uk does not shadow /share-cards/uk" CARD-UK
card 200 "$www_port" "/share-cards/pl/f0123456789abcd.jpg" "...and on the www. vhost, which redirects everything ELSE" CARD-PL
card 200 "$port" "/share-cards/pl/f0123456789abcd.jpg?v=0123456789abcdef" "the ?v= a page names is ignored: the one file per film is served" CARD-PL
card 200 "$port" "/share-cards/pl/f0123456789abcd.jpg?v=ffffffffffffffff" "...and a STALE ?v= gets the latest card, not a 404" CARD-PL
cc="$(header_of "$port" "/share-cards/pl/f0123456789abcd.jpg?v=0123456789abcdef" Cache-Control)"
if [ "$cc" = "public, max-age=31536000, immutable" ]; then echo "  ok  a versioned card is cached for a year as immutable (its ?v= names its content)"
else echo "  FAILED Cache-Control for ?v= was '$cc'"; failed=1; fi
cc="$(header_of "$port" "/share-cards/pl/f0123456789abcd.jpg" Cache-Control)"
if [ "$cc" = "public, max-age=300" ]; then echo "  ok  ...but the BARE path, whose file every re-render replaces, only for five minutes"
else echo "  FAILED Cache-Control for the bare path was '$cc', wanted public, max-age=300"; failed=1; fi
cc="$(header_of "$port" "/share-cards/pl/f0123456789abcd.jpg?utm_source=x" Cache-Control)"
if [ "$cc" = "public, max-age=300" ]; then echo "  ok  ...and so is one with another query but no v"
else echo "  FAILED Cache-Control without v was '$cc', wanted public, max-age=300"; failed=1; fi
ct="$(header_of "$port" "/share-cards/pl/f0123456789abcd.jpg" Content-Type)"
if [ "$ct" = "image/jpeg" ]; then echo "  ok  ...as image/jpeg"
else echo "  FAILED Content-Type was '$ct', wanted image/jpeg"; failed=1; fi
card 404 "$port" "/share-cards/pl/f999.jpg" "a missing card is a 404, not the app"
cc="$(header_of "$port" "/share-cards/pl/f999.jpg" Cache-Control)"
case "$cc" in *immutable*) echo "  FAILED a 404 is cached as immutable ('$cc'), so a card written later stays missing"; failed=1 ;;
  *) echo "  ok  ...and the 404 is not cached as immutable" ;; esac
card 200 "$port" "/share-cards/pl/city-poznan.jpg" "a city card that exists is served" CITY-PL
loc="$(header_of "$port" "/share-cards/uk/city-new-town.jpg" Location)"
st="$(curl -s -o /dev/null -w '%{http_code}' -A "$HUMAN" "http://127.0.0.1:$port/share-cards/uk/city-new-town.jpg")"
if [ "$st" = 302 ] && [ "$loc" = "/share-card-fallback/uk" ]; then echo "  ok  a city card not drawn yet goes to the app's home-card fallback, not a 404"
else echo "  FAILED a missing city card answered $st -> '$loc', wanted 302 -> /share-card-fallback/uk"; failed=1; fi
card 404 "$port" "/share-cards/pl/city-x.jpg.k3sworker1-7-deadbeef.tmp" "...but a city card still being written is a 404, like any temp"
card 404 "$port" "/share-cards/pl/"   "the country directory is never listed"
card 404 "$port" "/share-cards/pl"    "...with or without its slash"
card 404 "$port" "/share-cards/"      "...nor the root"
card 404 "$port" "/share-cards/pl/f3.jpg.k3sworker1-7-deadbeef.tmp" "a card still being written (.tmp) is not served"
card 404 "$port" "/share-cards/pl/.posters/f0123456789abcd.jpg" "the worker's poster cache (.posters/) is not served"
card 404 "$port" "/share-cards/pl/.base/f0123456789abcd.jpg" "...nor its card bases (.base/)"
card 404 "$port" "/share-cards/pl/.hidden.jpg" "...nor any dot-file"
card 404 "$port" "/share-cards/shallow.jpg" "only <cc>/<file> is a card; a file one level up is not"
# TRAVERSAL. Caddy's path matcher decodes and cleans the path BEFORE matching, so every spelling of
# `..` that climbs out of the directory resolves to a path outside `/share-cards/*` and goes to the
# app (502 here) -- it never reaches `file_server` at all. The SECRET check in `card` is the part
# that matters: whatever answers, it is never the file outside the root.
card 502 "$port" "/share-cards/pl/../../secret.jpg" "a literal ../ is cleaned to /secret.jpg before matching, so it never reaches the disk"
card 502 "$port" "/share-cards/pl/..%2f..%2fsecret.jpg" "...and so is an encoded ../"
card 502 "$port" "/share-cards/pl/%2e%2e/%2e%2e/secret.jpg" "...and an encoded .. segment"
card 404 "$port" "/share-cards/pl/../uk/f999.jpg" "a .. that stays inside /share-cards is cleaned and still only finds cards"
card 502 "$port" "/uk/share-cards/uk/h0123456789abcdef0123.jpg" "/uk/share-cards/... is the UK app's path, not the disk's"
card 301 "$www_port" "/poznan/" "the www. vhost still redirects everything that is not a card"

# THE APPS' PROMETHEUS EXPOSITION IS NOT PUBLIC. Prometheus scrapes each pod's NodePort on the
# private network (10.20.0.12:309xx, scrape-kinowo-apps.yaml) and never comes through here, so the
# public answer is a 404 -- not a 403, which would confirm there is something behind it. Each
# country's app answers /metrics both at the root (AppLoader.rootOperationalRoutes) and under its
# mount, so both spellings are asked, for every mounted country. /health and /ready are NOT private:
# they say nothing a page load does not, and stay reachable.
echo "==> the apps' metrics are not published"
check 404 "$HUMAN" "/metrics"            "/metrics on the apex is a 404, not the PL pod's exposition"
for cc in uk de us es; do
  check 404 "$HUMAN" "/$cc/metrics"      "...nor /$cc/metrics, the same endpoint under the $cc mount"
done
check 404 "$HUMAN" "/metrics/"           "...nor with a trailing slash"
check 404 "$HUMAN" "/uk/metrics/"        "...under a mount either"
check 404 "$HUMAN" "/metrics?name[]=up"  "...nor with a query string"
check 404 "$HUMAN" "/METRICS"            "...nor in another case"
check 404 "$HUMAN" "/%6detrics"          "...nor percent-encoded"
check 404 "$HUMAN" "//metrics"           "...nor behind a doubled slash"
check 502 "$HUMAN" "/health"             "/health still reaches the app"
check 502 "$HUMAN" "/ready"              "...and so does /ready"
check 502 "$HUMAN" "/uk/health"          "...under a mount too"
check 502 "$HUMAN" "/poznan/metrics-of-success" "only the metrics PATH is hidden, not every path that starts with the word"
got="$(curl -s -o /dev/null -w '%{http_code}' -A "$HUMAN" "http://127.0.0.1:$filmowo_port/metrics")"
if [ "$got" = 404 ]; then echo "  ok  ...and on filmowo.kinowo.net, whose upstream is a bare reverse_proxy"
else echo "  FAILED filmowo.kinowo.net/metrics -> $got, wanted 404"; failed=1; fi
got="$(curl -s -o /dev/null -w '%{http_code}' -A "$HUMAN" "http://127.0.0.1:$filmowo_port/")"
if [ "$got" = 502 ]; then echo "  ok  ...which still proxies everything else"
else echo "  FAILED filmowo.kinowo.net/ -> $got, wanted 502"; failed=1; fi

# HSTS: one year, still without preload or includeSubDomains (both one-way doors -- see the vhost).
echo "==> what HSTS the vhost promises"
hsts="$(curl -s -o /dev/null -D - -A "$HUMAN" "http://127.0.0.1:$port/us/florence/" | tr -d '\r' | awk -F': ' 'tolower($1)=="strict-transport-security"{print $2}')"
if [ "$hsts" = "max-age=31536000" ]; then echo "  ok  browsers are told to stay on https for a year"
else echo "  FAILED Strict-Transport-Security was '$hsts', wanted max-age=31536000"; failed=1; fi

echo "==> the Retry-After a throttled crawler is handed"
retry="$(curl -s -o /dev/null -D - -A "$META" "http://127.0.0.1:$port/us/florence/movies" | tr -d '\r' | awk -F': ' '/^[Rr]etry-[Aa]fter/{print $2}')"
if [ "$retry" = "3600" ]; then echo "  ok  429 carries Retry-After: 3600, which is the half that reduces the RATE"
else echo "  FAILED Retry-After was '$retry', wanted 3600"; failed=1; fi

logs_check() { # <expected status> <curl auth args or -> <path> <what it proves>
  local want="$1" auth="$2" path="$3" why="$4" got
  if [ "$auth" = "-" ]; then got="$(curl -s -o /dev/null -w '%{http_code}' "http://127.0.0.1:$logs_port$path")"
  else got="$(curl -s -o /dev/null -w '%{http_code}' -u "$auth" "http://127.0.0.1:$logs_port$path")"; fi
  if [ "$got" = "$want" ]; then printf '  ok  %s\n' "$why"
  else printf '  FAILED %s\n         %s -> %s, wanted %s\n' "$why" "$path" "$got" "$want"; failed=1; fi
}

# ------------------------------------------------------------------------------------------------
# THE GOOGLE DOOR, AND THE TWO WAYS IT GOES WRONG WITHOUT LOOKING WRONG
# ------------------------------------------------------------------------------------------------
#
# oauth2-proxy is STOOD IN FOR rather than run, because what is under test is Caddy's arrangement of
# the check and not Google's answer to it. The stub plays both parts a session can be in: it says
# 202 when the request carries `X-Test-Session`, and 401 when it does not, which is exactly the
# contract `forward_auth` consumes. That is enough to tell apart:
#
#   1. THE LOOP. If the check also covered `/oauth2/*`, the redirect it issues would point at a
#      path that is itself redirected, and a browser would bounce between the door and the doorbell
#      until it gave up. The `route` wrapper in roles/public-proxy.nix is what prevents that, and
#      it CANNOT be seen in the rendered config -- it is a property of Caddy's directive order.
#   2. THE DEAD END. A bare 401 is a correct answer and a useless one for a person; the point is to
#      be sent to Google with the page you wanted preserved, so you arrive back at it.
#
# And with a session in hand, the path restrictions must still hold: signing in buys READING the
# logs, never writing or erasing them.
logs_check() { # <expected status> <"in"|"out"> <path> <what it proves>
  local want="$1" session="$2" path="$3" why="$4" got
  if [ "$session" = "in" ]; then
    got="$(curl -s -o /dev/null -H "X-Test-Session: yes" -w '%{http_code}' "http://127.0.0.1:$logs_port$path")"
  else
    got="$(curl -s -o /dev/null -w '%{http_code}' "http://127.0.0.1:$logs_port$path")"
  fi
  if [ "$got" = "$want" ]; then printf '  ok  %s\n' "$why"
  else printf '  FAILED %s\n         %s -> %s, wanted %s\n' "$why" "$path" "$got" "$want"; failed=1; fi
}

echo "==> with no Google session"
logs_check 302 out "/select/vmui/" "the UI is not served, you are sent to sign in"
logs_check 302 out "/"             "...and so is the bare root"
logs_check 302 out "/insert/jsonline" "an unpublished path asks for a login FIRST, so it cannot be enumerated"

loc="$(curl -s -o /dev/null -D - "http://127.0.0.1:$logs_port/select/vmui/" | tr -d '\r' | awk -F': ' '/^[Ll]ocation/{print $2}')"
case "$loc" in
  */oauth2/start*rd=*) echo "  ok  the redirect carries the page you asked for, so you land back on it" ;;
  *) echo "  FAILED sign-in redirect was '$loc', wanted /oauth2/start with an rd="; failed=1 ;;
esac

echo "==> the sign-in flow is NOT itself behind the check"
logs_check 200 out "/oauth2/start"    "the door does not require having gone through the door"
logs_check 200 out "/oauth2/callback" "...and neither does the callback Google returns to"
if [ "$(curl -s --max-time 5 "http://127.0.0.1:$logs_port/oauth2/start")" = "OAUTH2PROXY-PAGE" ]; then
  echo "  ok  /oauth2/* reaches the sign-in proxy, not the store behind it"
else
  echo "  FAILED /oauth2/start did not reach the proxy"; failed=1
fi

echo "==> signed in, what the session actually buys"
logs_check 502 in "/select/vmui/"             "the UI is reached (502: no store on this laptop)"
logs_check 502 in "/select/logsql/query?query=*" "...and so is the query API the UI calls"
logs_check 404 in "/insert/jsonline"          "ingest is NOT published, even signed in"
logs_check 404 in "/delete/run_task"          "deletion is NOT published, even signed in"
logs_check 404 in "/metrics"                  "the store's own metrics stay private"
logs_check 404 in "/internal/force_flush"     "...and its internal endpoints"

# THE WRITE DOOR (agentctl's shipper): one bearer token, one method, one path. Each case is a way it
# could be quietly wrong -- open to everyone, open to an empty token (an unreadable file reads empty),
# publishing more than insert, or reading the body of an unauthenticated caller.
echo "==> the insert door: a bearer token buys POST /insert/jsonline and nothing else"
ingest_check() { # <expected "status body"> <method> <path> <what it proves> [curl args...]
  local want="$1" method="$2" path="$3" why="$4" got; shift 4
  got="$(curl -s -o "$work/ingest.body" -w '%{http_code}' -X "$method" "$@" "http://127.0.0.1:$logs_port$path")"
  got="$got $(cat "$work/ingest.body" 2>/dev/null)"
  if [ "${got% }" = "$want" ]; then printf '  ok  %s\n' "$why"
  else printf '  FAILED %s\n         %s %s -> %s, wanted %s\n' "$why" "$method" "$path" "$got" "$want"; failed=1; fi
}
ingest_check "200 INSERTED" POST "/insert/jsonline?_stream_fields=source" "the right token inserts, with no Google session" \
  -H "Authorization: Bearer $ingest_token" --data-binary '{"_msg":"x"}'
ingest_check "401 unauthorized" POST "/insert/jsonline" "no Authorization is refused" --data-binary '{"_msg":"x"}'
ingest_check "401 unauthorized" POST "/insert/jsonline" "a wrong token is refused" -H "Authorization: Bearer nope" --data-binary '{"_msg":"x"}'
ingest_check "401 unauthorized" POST "/insert/jsonline" "an EMPTY bearer is refused (an unreadable token file must admit nobody)" \
  -H "Authorization: Bearer " --data-binary '{"_msg":"x"}'
ingest_check "401 unauthorized" POST "/insert/jsonline" "the token with a suffix is refused" -H "Authorization: Bearer ${ingest_token}x" --data-binary '{"_msg":"x"}'
ingest_check "401 unauthorized" POST "/insert/jsonline" "a Google session does not substitute for the token" \
  -H "X-Test-Session: yes" --data-binary '{"_msg":"x"}'
ingest_check "302" GET "/insert/jsonline" "the right token on another METHOD asks Google" -H "Authorization: Bearer $ingest_token"
ingest_check "302" POST "/select/logsql/query" "the token does not read: the query path asks Google" -H "Authorization: Bearer $ingest_token"
ingest_check "302" POST "/delete/run_task" "...and does not delete" -H "Authorization: Bearer $ingest_token"
ingest_check "302" POST "/insert/loki/api/v1/push" "...and no other insert path is published" -H "Authorization: Bearer $ingest_token"
head -c 9000000 /dev/zero > "$work/big.body"
got="$(curl -s -o /dev/null -w '%{http_code}' -X POST -H "Authorization: Bearer $ingest_token" --data-binary "@$work/big.body" "http://127.0.0.1:$logs_port/insert/jsonline")"
if [ "$got" = "413" ]; then echo "  ok  a 9 MB body is refused (413), over the 8 MB cap"
else echo "  FAILED a 9 MB body answered $got, wanted 413"; failed=1; fi

echo "==> where the bare paths go, once you are through the door"
loc="$(curl -s -o /dev/null -D - -H "X-Test-Session: yes" "http://127.0.0.1:$logs_port/" | tr -d '\r' | awk -F': ' '/^[Ll]ocation/{print $2}')"
if [ "$loc" = "/select/vmui/" ]; then echo "  ok  / redirects to the UI"
else echo "  FAILED / redirected to '$loc', wanted /select/vmui/"; failed=1; fi
loc="$(curl -s -o /dev/null -D - -H "X-Test-Session: yes" "http://127.0.0.1:$logs_port/select" | tr -d '\r' | awk -F': ' '/^[Ll]ocation/{print $2}')"
if [ "$loc" = "/select/" ]; then echo "  ok  /select without its slash is redirected, not 404'd"
else echo "  FAILED /select redirected to '$loc', wanted /select/"; failed=1; fi

echo "==> what grafana.kinowo.net admits without a Google session"
grafana_check() { # <expected "status body"> <method> <path> <what it proves> [curl args...]
  local want="$1" method="$2" path="$3" why="$4" got; shift 4
  got="$(curl -s -o "$work/grafana.body" -w '%{http_code}' -X "$method" "$@" "http://127.0.0.1:$grafana_port$path")"
  got="$got $(cat "$work/grafana.body" 2>/dev/null)"
  if [ "${got% }" = "$want" ]; then printf '  ok  %s\n' "$why"
  else printf '  FAILED %s\n         %s %s -> %s, wanted %s\n' "$why" "$method" "$path" "$got" "$want"; failed=1; fi
}
grafana_check "200 PROMETHEUS-OTLP" POST /ci/otlp/v1/metrics "CI's token reaches Prometheus's OTLP receiver" \
  -H "Authorization: Bearer ci-token"
grafana_check "401" POST /ci/otlp/v1/metrics "a token Grafana rejects does not" \
  -H "Authorization: Bearer stolen"
grafana_check "401" POST /ci/otlp/v1/metrics "a FORGED sign-in header is stripped before Grafana is asked" \
  -H "X-Auth-Request-Email: pawel@bitcashier.io"
grafana_check "302" GET /ci/otlp/v1/metrics "only the exact method is gated by token; the rest asks Google"
grafana_check "302" POST /api/v1/otlp/v1/metrics "Prometheus's own path is not published"
grafana_check "200 PROMETHEUS-QUERY q=up" GET "/ci/prom/api/v1/query?query=up" "the Viewer token reaches Prometheus's instant query, query string intact" \
  -H "Authorization: Bearer ci-token"
grafana_check "401" GET "/ci/prom/api/v1/query?query=up" "an unauthenticated instant query is refused (Grafana answers 401)"
grafana_check "401" GET "/ci/prom/api/v1/query?query=up" "a token Grafana rejects does not read" \
  -H "Authorization: Bearer stolen"
grafana_check "401" GET "/ci/prom/api/v1/query?query=up" "a FORGED sign-in header is stripped before Grafana is asked" \
  -H "X-Auth-Request-Email: pawel@bitcashier.io"
grafana_check "302" POST "/ci/prom/api/v1/query" "only GET is gated: a POST asks Google" -H "Authorization: Bearer ci-token"
grafana_check "302" GET "/ci/prom/api/v1/query_range?query=up" "query_range is not published, even with the token" -H "Authorization: Bearer ci-token"
grafana_check "302" GET "/ci/prom/api/v1/admin/tsdb/snapshot" "the admin API is not published, even with the token" -H "Authorization: Bearer ci-token"
grafana_check "302" GET "/api/v1/query?query=up" "Prometheus's own query path is not published" -H "Authorization: Bearer ci-token"
grafana_check "200 ANNOTATION" POST /api/annotations "the deploy marker's exemption still reaches Grafana"
grafana_check "200 ANNOTATION" POST /api/annotations "...with a forged sign-in header stripped" \
  -H "X-Auth-Request-Email: pawel@bitcashier.io"

echo "==> grafana.kinowo.net waits out a Grafana restart instead of answering 502"
# Grafana comes up 3 s AFTER the request is sent: a proxy that waits answers 200, one that does
# not answers 502 at once.
( sleep 3; exec python3 -B -c '
import http.server, sys
class H(http.server.BaseHTTPRequestHandler):
    def answer(self):
        self.send_response(200); self.send_header("Content-Length", "12"); self.end_headers()
        self.wfile.write(b"LATE-GRAFANA")
    do_GET = do_POST = answer
    def log_message(self, *a): pass
http.server.HTTPServer(("127.0.0.1", int(sys.argv[1])), H).serve_forever()
' "$grafana_late_stub_port" ) &
late_grafana=$!
: > "$work/late.body"
got="$(curl -s -m 30 -o "$work/late.body" -w '%{http_code}' -X POST "http://127.0.0.1:$grafana_late_port/api/annotations")"
got="$got $(cat "$work/late.body")"
kill "$late_grafana" 2>/dev/null; wait "$late_grafana" 2>/dev/null
if [ "$got" = "200 LATE-GRAFANA" ]; then echo "  ok  a request during a Grafana restart is held until it listens again"
else echo "  FAILED a request during a Grafana restart answered '$got', wanted '200 LATE-GRAFANA'"; failed=1; fi

[ "$failed" = 0 ] && echo "  ok  public proxy behaves" || { echo; echo "caddy log:"; sed 's/^/    /' "$work/caddy.log" | tail -20; }
exit "$failed"
