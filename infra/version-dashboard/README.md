# kinowo dashboard

http://127.0.0.1:8788 — two pages from one process:

- **/nixos** — what every NixOS host in the fleet is running (roster from the flake, running state
  from Prometheus over ssh to monitoring-1), and "Bring to latest…" to activate the closure CI
  already staged (check → switch). "Reboot N machines that need it…"
  (shown only while a host owes one) runs `infra/bin/rolling-reboot` -- fleetkit's rolling reboot
  with this fleet's profile (`infra/bin/rolling_reboot_profile.py`) -- as bitcashier's page does: its `--dry-run` plan first, then, confirmed,
  `--yes --only <that plan's hosts>`, one host at a time; Stop ends it after the host in progress.
- **/mobile** — what's in `ios/` and `android/` that neither store has shipped yet, diffed from
  each platform's own live version, and the release button. The page and the release lane
  (`scripts/mobile-ship.sh`) are **mobile-tools'** (`~/projects/mobile-tools`, shared with
  bitcashier's dashboard; its README describes both); `src/mobile-project.ts` is only Kinowo's
  configuration: app ids, privacy-policy links, store languages, the `movies` vault keys, and the
  run state in `~/.cache/kinowo-nixos-dashboard/mobile-release/`. Like fleetkit it is a git
  dependency on a tag.
  One release of a version runs at a time (`kinowo-mobile-release-<version>.lock` in the temp directory,
  `$TMPDIR`). A run that dies while taking over a stale lock leaves `<lock>.takeover` behind, which is never
  taken over: when no release is running, remove it by hand and run again.

Layout: `src/` holds the process (server, the `pages.ts` composition root), the fleet page and the
thin entry points of the mobile lane (`mobile-ship.ts`, `android-signed.ts`); `src/shared/` and
`src/host/` what they build on (config, the command, HTTP and file seams, fleetkit's html/store).

**/nixos is fleetkit's page** (`~/bitcashier/fleetkit`, GitHub `pawelkrupinski/fleetkit`), the same one
bitcashier's dashboard serves; `src/fleet.ts` is only this fleet's configuration of it (root at each
host's public address, no jump host, Prometheus through monitoring-1, GitHub read with `gh`'s login and
the checkout's cached `origin/main` when it cannot be). Its own tests run in fleetkit. It
is a git dependency on a tag (`#vX.Y.Z` in package.json): a bump changes package-lock.json, which
autodeploy answers with `npm ci` and a restart. `lifecycle.ts`, `shared/store.ts`, `shared/html.ts` and
`web/live.ts` re-export fleetkit's, so there is one drain and one store class.

TypeScript (Fastify + tsx, Node ≥ 24). State is read in the background and pushed to open tabs
over server-sent events; nothing builds on request. Same shape as
`~/bitcashier/version-dashboard` (port 8787).

```
npm ci
npm run service install   # launchd: com.kinowo.nixos-dashboard + its /healthz watchdog
npm run restart           # by hand: lint + test, then SIGTERM; running switches drain first
npm run service status    # launchd state + /healthz
npm run service logs      # ~/.kinowo-dashboard-logs/
npm run once              # print the fleet once as text and exit (never serves, never acts)
npm test                  # vitest; setup refuses every real command and network call
npm run lint              # tsc + type-aware oxlint
```

**Autodeploy.** launchd runs it from the root checkout with `KINOWO_AUTODEPLOY=1`, so merging to
main is the deploy (fleetkit's `server/autodeploy`, as on bitcashier's dashboard; agentctl keeps the
root checkout at main): the server notices its own source change, runs `npm ci` if
the lockfile moved, type-checks, and exits for KeepAlive to start the new code. It waits for running
checks, switches and rolling reboots first, since a restart would end a reboot after its current host. A change that does not type-check is logged and the old code keeps
serving. Never `tsx watch` in service: a watch restart kills a switch mid-ssh.
