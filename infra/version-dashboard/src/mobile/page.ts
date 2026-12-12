import type { FastifyInstance } from "fastify";
import { homedir } from "node:os";
import { join } from "node:path";
import { ascApi, playClient, RELEASE_SECRET_NAMES, SECRETS_BIN, VAULT_NAMESPACE, vaultSecrets } from "../app-stores/clients.js";
import { CACHE_DIR, REPO_DIR } from "../shared/config.js";
import { nodeFiles, nodeRunFiles } from "../host/files.js";
import { systemClock, systemEnvironment } from "../host/system.js";
import type { Page } from "../shared/page.js";
import { buildMobile, type MobileSources } from "./build.js";
import { restartSelf, type Executor } from "../shared/exec.js";
import type { HttpClient } from "../shared/http.js";
import { MobileLive } from "./live.js";
import type { MobileState } from "./model.js";
import { detachedProcessesOver, ReleaseRuns } from "./release-run.js";
import { androidReleaseState, iosReleaseState } from "./stores.js";
import { renderMobile } from "./view.js";

type WakeSource = { readonly onWake: (listener: () => void) => void };

/** The real sources: this checkout's git, App Store Connect and the Play Developer API. */
export function mobileSources(run: Executor, http: HttpClient, repoDir: string = REPO_DIR): MobileSources {
  const secrets = vaultSecrets(run).get;
  const asc = ascApi(secrets, http);
  const play = playClient(secrets, http);
  return { run, repoDir, ios: () => iosReleaseState(asc.get), android: () => androidReleaseState(play), now: systemClock };
}

/**
 * What the release lane's builds need that launchd's PATH lacks: Gradle's JDK (sdkman's current
 * java) and the Android SDK, both where a login shell on this Mac finds them.
 */
export function releaseEnvironment(home: string, exists: (path: string) => boolean, basePath: string): Record<string, string> {
  const env: Record<string, string> = {};
  const path = [basePath];
  const java = join(home, ".sdkman", "candidates", "java", "current");
  if (exists(java)) {
    env.JAVA_HOME = java;
    path.unshift(join(java, "bin"));
  }
  const android = "/opt/homebrew/share/android-commandlinetools";
  if (exists(android)) env.ANDROID_HOME = android;
  env.PATH = path.filter(Boolean).join(":");
  return env;
}

/** The live page over real sources: builds from them, the system clock, SIGTERM to restart. */
export function liveOver(sources: MobileSources): MobileLive {
  return new MobileLive({ build: () => buildMobile(sources), now: systemClock, restart: restartSelf });
}

/** The real release runs: scripts/mobile-ship.sh under the vault, its state outside the repository. */
function mobileReleaseRuns(live: MobileLive): ReleaseRuns {
  return new ReleaseRuns({
    script: join(REPO_DIR, "scripts", "mobile-ship.sh"),
    cwd: REPO_DIR,
    env: releaseEnvironment(homedir(), (path) => nodeFiles.exists(path), systemEnvironment().PATH ?? ""),
    secrets: { bin: SECRETS_BIN, namespace: VAULT_NAMESPACE, names: RELEASE_SECRET_NAMES },
    stateDir: join(CACHE_DIR, "mobile-release"),
    processes: detachedProcessesOver(nodeRunFiles),
    files: nodeRunFiles,
    now: systemClock,
    publish: (run) => live.showRelease(run),
  });
}

/** The production page: real stores and git through `run` and `http`, the vault unlocked through `run`. */
export function createLiveMobilePage(wake: WakeSource, run: Executor, http: HttpClient): Page<MobileState> & { live: MobileLive } {
  return createMobilePage(wake, liveOver(mobileSources(run, http)), vaultSecrets(run).unlock);
}

export function createMobilePage(
  wake: WakeSource,
  live: MobileLive,
  unlockVault: () => Promise<void>,
  releases: ReleaseRuns = mobileReleaseRuns(live),
): Page<MobileState> & { live: MobileLive } {
  // A sleep outlives the 10-minute timer; the page re-reads the stores as soon as the Mac wakes.
  wake.onWake(() => void live.rebuild());
  return {
    name: "mobile",
    path: "/mobile",
    title: "Mobile releases",
    store: live.store,
    live,
    start: () => {
      live.start();
      releases.resume();
    },
    stop: () => {
      live.stop();
      releases.stop();
    },
    renderBody: (snapshot) => renderMobile(snapshot.state, systemClock()).__raw,
    routes: (app) => mobileRoutes(app, live, unlockVault, releases),
  };
}

/** The page's buttons: refresh, the vault's Touch ID unlock and the release runs. */
function mobileRoutes(app: FastifyInstance, live: MobileLive, unlockVault: () => Promise<void>, releases: ReleaseRuns): void {
  // Starts a build and answers at once: the new state reaches every tab over the event stream,
  // so the wait is visible on the page rather than in a request somebody is staring at.
  app.post("/mobile/refresh", async () => {
    void live.rebuild();
    return { ok: true };
  });
  // Pops a Touch ID dialog on this Mac naming the dashboard's own process; the grant lasts until
  // the dashboard restarts. Answers once the person has touched the sensor (or refused).
  app.post("/mobile/unlock-vault", async () => {
    try {
      await unlockVault();
    } catch (error) {
      return { ok: false, error: error instanceof Error ? error.message : String(error) };
    }
    void live.rebuild();
    return { ok: true };
  });
  // The release button: `{"mode": "plan"}` is the dry run, `{"mode": "release", "notes": {"pl": …}}` ships under a
  // fresh plan. Answers once the run has started; its output reaches the page as snapshots, and
  // the run outlives this process (see release-run.ts).
  app.post<{ Body: { mode?: unknown; notes?: unknown } }>("/mobile/release", async (request, reply) => {
    const { mode, notes } = request.body ?? {};
    if (mode !== "plan" && mode !== "release") return reply.code(400).send({ error: "mode must be plan or release" });
    if (notes !== undefined && (typeof notes !== "object" || notes === null)) return reply.code(400).send({ error: "notes must be an object" });
    const answer = releases.start(mode, (notes ?? {}) as Record<string, unknown>);
    return reply.code(answer.status).send(answer.payload);
  });
}
