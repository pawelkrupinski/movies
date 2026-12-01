/**
 * One command from main to both stores: inspect → plan → (bump main) → build both in parallel from
 * ONE commit → submit iOS → promote Android.
 *
 * ORDER OF THE PUBLIC STEPS. Nothing reaches a user until both builds have uploaded: a failed
 * build leaves an unsubmitted App Store build and an internal-track Play build, both invisible.
 * Then iOS is submitted BEFORE Android is promoted, because a submission can be cancelled and a
 * production release cannot be taken back -- if Apple's readiness check refuses the version, Play
 * has not moved and a rerun finishes the job (plan.ts's FINISH) under the same version.
 *
 * ONE COMMIT. Both builds run in one detached worktree at the release commit, locally: the Android
 * CI dispatch builds whatever main's head is when it starts (not necessarily this commit), and its
 * run_number version codes are now far below Play's epoch-second ones.
 */
import { join } from "node:path";
import { RELEASE_REMOTE } from "../shared/config.js";
import { describeFailure } from "../values/failures.js";
import type { Executor } from "../shared/exec.js";
import type { WorkFiles } from "../host/files.js";
import { retryingReads, type AscApi, type PlayApi, type Secrets, type Sleep } from "../app-stores/clients.js";
import { inspectAndroid, internalBuildFor, nextVersionCode, promoteAndroid, type AndroidState } from "./android.js";
import { deliveryUuid, describeIosPlan, existingBuild, inspectIos, planIosVersion, submitIos, type IosState } from "./ios.js";
import type { Notes } from "./notes.js";
import { APP_PATHS, planRelease, storeVersion, tagName, type Plan, type Platform } from "./plan.js";
import { withAndroidSigning } from "./signing.js";

export interface ReleaseDeps {
  readonly asc: AscApi;
  readonly play: PlayApi;
  readonly run: Executor;
  readonly sleep: Sleep;
  readonly log: (line: string) => void;
  readonly nowSeconds: () => number;
  /** The Touch ID vault: the Android upload keystore, its passwords and the Play service account. */
  readonly secrets: Secrets;
  /** The main checkout (android/local.properties lives only there). */
  readonly repoDir: string;
  /** Where the release worktree and build logs go. */
  readonly workDir: string;
  readonly files: WorkFiles;
  /** This process's id, and whether another is running: the release lock's owner and its staleness. */
  readonly processes: { readonly pid: number; alive(pid: number): boolean };
}

export interface ReleaseOptions {
  readonly dryRun: boolean;
  readonly requested?: string;
  readonly force?: boolean;
  readonly notes: Notes;
  readonly overwriteNotes: boolean;
  /** Release to this store only, leaving the other exactly as it is (a one-store fix while the other is in review). */
  readonly only?: Platform;
}

const STORE_NAME: Record<Platform, string> = { ios: "the App Store", android: "Google Play" };

const MINUTE = 60_000;

class Git {
  constructor(private readonly deps: ReleaseDeps) {}

  async run(args: readonly string[], cwd = this.deps.repoDir, env?: Record<string, string>): Promise<string> {
    const argv = ["git", ...args];
    const result = await this.deps.run(argv, { cwd, timeoutMs: 5 * MINUTE, ...(env ? { env } : {}) });
    if (result.code !== 0) throw new Error(describeFailure(argv, result));
    return result.stdout.trim();
  }

  async succeeds(args: readonly string[], cwd = this.deps.repoDir): Promise<boolean> {
    return (await this.deps.run(["git", ...args], { cwd, timeoutMs: 5 * MINUTE })).code === 0;
  }

  /** Every mobile-* tag on the release remote → the commit it points at (peeled). */
  async remoteTags(): Promise<Map<string, string>> {
    const tags = new Map<string, string>();
    for (const line of (await this.run(["ls-remote", "--tags", RELEASE_REMOTE, "refs/tags/mobile-*"])).split("\n")) {
      const [sha, ref] = line.split("\t");
      if (!sha || !ref) continue;
      const name = ref.replace(/^refs\/tags\//, "").replace(/\^\{\}$/, "");
      // An annotated tag lists the tag object then the peeled commit (`^{}`); the commit wins.
      if (ref.endsWith("^{}") || !tags.has(name)) tags.set(name, sha);
    }
    return tags;
  }
}

export interface Inspection {
  readonly mainSha: string;
  readonly onMain: string;
  readonly ios: IosState;
  readonly android: AndroidState;
  readonly tags: ReadonlyMap<string, string>;
  readonly plan: Plan;
}

export async function inspect(deps: ReleaseDeps, options: Pick<ReleaseOptions, "requested" | "force" | "only">): Promise<Inspection> {
  const git = new Git(deps);
  await git.run(["fetch", "--quiet", RELEASE_REMOTE, "main"]);
  const mainSha = await git.run(["rev-parse", `${RELEASE_REMOTE}/main`]);
  const onMain = await git.run(["show", `${mainSha}:mobile-version.txt`]);
  const [ios, android, tags] = await Promise.all([inspectIos(deps.asc), inspectAndroid(deps.play), git.remoteTags()]);
  // A tag's commit may not be local yet, and the diff below needs it. --force: the lanes force-move
  // these tags on a re-upload, so a stale local copy must not win.
  await git.run(["fetch", "--quiet", "--force", RELEASE_REMOTE, "refs/tags/mobile-*:refs/tags/mobile-*"]);
  const tagShas = [...new Set(tags.values())];
  const unchanged = new Map<string, boolean>();
  for (const sha of tagShas) unchanged.set(sha, await git.succeeds(["diff", "--quiet", sha, mainSha, "--", ...APP_PATHS]));
  const plan = planRelease({ onMain, ios, android, tags, appUnchangedSince: (sha) => unchanged.get(sha) ?? false, ...options });
  return { mainSha, onMain, ios, android, tags, plan };
}

export function describeInspection(inspection: Inspection, only?: Platform): string[] {
  const { ios, android, plan } = inspection;
  const lines = [
    `main        ${inspection.mainSha.slice(0, 9)}  mobile-version.txt ${inspection.onMain}`,
    `App Store   ${storeVersion(inspection, "ios") ?? "none"}${ios.pending ? `  (pending: ${ios.pending.versionString} ${ios.pending.state})` : ""}`,
    `Play        ${storeVersion(inspection, "android") ?? "none"}${android.unreleased.length ? `  (testing tracks: ${android.unreleased.join(", ")})` : ""}`,
  ];
  if (plan.kind === "nothing") return [...lines, `→ nothing to release: ${plan.reason}`];
  const { decision } = plan;
  lines.push(`→ ${decision.version}: ${decision.reason}${decision.bump ? ` (main will be bumped to ${decision.version})` : ""}`);
  let iosPlan: string;
  try {
    iosPlan = describeIosPlan(planIosVersion(ios, decision.version), decision.version);
  } catch (error) {
    iosPlan = `BLOCKED: ${(error as Error).message}`;
  }
  const skipped = (platform: Platform) => only !== undefined && only !== platform;
  lines.push(skipped("ios") ? `  iOS      left as it is (--only ${only})` : `  iOS      archive + upload → ${iosPlan} → submit for review`);
  lines.push(skipped("android") ? `  Android  left as it is (--only ${only})` : `  Android  build + upload to internal → promote to production`);
  return lines;
}

export async function release(given: ReleaseDeps, options: ReleaseOptions): Promise<void> {
  const deps = { ...given, asc: retryingReads(given.asc, given.sleep) };
  const { log } = deps;
  const inspection = await inspect(deps, options);
  describeInspection(inspection, options.only).forEach((line) => log(line));
  const { plan } = inspection;
  if (plan.kind === "nothing" || options.dryRun) return;
  const { version } = plan.decision;
  if (options.only !== "android") planIosVersion(inspection.ios, version); // throws on an approved-but-unreleased record, before any build

  const lock = await lockVersion(deps, version);
  try {
    await releaseVersion(deps, options, inspection, version);
  } finally {
    await deps.files.remove(lock);
  }
}

/**
 * ONE RELEASE OF A VERSION AT A TIME. Each run of a version works in the same worktree, and starts by
 * removing whatever is there -- without this, a second run deleted the first one's worktree in the
 * middle of its Gradle or Xcode build. A lock left by a run that died (its process gone) is taken over.
 */
async function lockVersion(deps: ReleaseDeps, version: string): Promise<string> {
  const { files, processes } = deps;
  const lock = join(deps.workDir, `kinowo-mobile-release-${version}.lock`);
  await files.ensureDir(deps.workDir);
  for (let attempt = 0; attempt < 2; attempt++) {
    if (await files.createExclusive(lock, String(processes.pid))) return lock;
    const holder = Number((await files.readText(lock).catch(() => "")).trim());
    if (lockHeld(holder, processes.alive(holder))) throw new Error(`a release of ${version} is already running (pid ${holder}); its lock is ${lock}`);
    await files.remove(lock);
  }
  throw new Error(`could not take the release lock ${lock}`);
}

/** Whether the lock's holder (the pid it names, 0 when unreadable) is a live run; otherwise the lock is stale and taken over. */
export function lockHeld(holder: number, alive: boolean): boolean {
  return holder > 0 && alive;
}

/** Which of the two builds this run does, and which an already-uploaded build from this very commit lets it skip. */
export interface BuildChoice {
  readonly included: boolean;
  readonly resumable: boolean;
}

/**
 * A build already uploaded for this version from this very commit is reused, not rebuilt: that is how a run that
 * stopped before anything went public picks up where it left off. Not after a bump, which made a new commit.
 */
export function buildChoices(
  inspection: Pick<Inspection, "tags">,
  version: string,
  releaseSha: string,
  bumped: boolean,
  only?: Platform,
): Record<Platform, BuildChoice> {
  const choice = (platform: Platform): BuildChoice => ({
    included: only === undefined || only === platform,
    resumable: !bumped && inspection.tags.get(tagName(platform, version)) === releaseSha,
  });
  return { ios: choice("ios"), android: choice("android") };
}

/** The message of a release whose build failed: what failed, and where to look. */
export function buildFailureMessage(failures: readonly string[], worktree: string, logs: string): string {
  return `build failed, nothing submitted or promoted (worktree kept at ${worktree}, logs in ${logs}):\n  ${failures.join("\n  ")}`;
}

async function releaseVersion(deps: ReleaseDeps, options: ReleaseOptions, inspection: Inspection, version: string): Promise<void> {
  const { log } = deps;
  const { plan } = inspection;
  if (plan.kind === "nothing") return;
  const git = new Git(deps);
  const worktree = join(deps.workDir, `kinowo-mobile-release-${version}`);
  const logs = join(deps.workDir, `kinowo-mobile-release-${version}-logs`);
  await deps.files.ensureDir(logs);
  if (deps.files.exists(worktree)) await git.run(["worktree", "remove", "--force", worktree]);
  await git.run(["worktree", "add", "--quiet", "--detach", worktree, inspection.mainSha]);

  let releaseSha = inspection.mainSha;
  if (plan.decision.bump) releaseSha = await bumpMain(deps, git, worktree, version);

  const choices = buildChoices(inspection, version, releaseSha, plan.decision.bump, options.only);
  const [ios, android] = await Promise.allSettled([
    (async () => {
      if (!choices.ios.included) return null;
      const resumed = choices.ios.resumable ? await existingBuild(deps.asc, version) : null;
      const buildId = resumed ?? (await buildIos(deps, worktree, logs));
      log(`[ios] ${resumed ? "resuming with already-uploaded" : "uploaded"} build ${buildId}`);
      return buildId;
    })(),
    (async () => {
      if (!choices.android.included) return null;
      const resumed = choices.android.resumable ? internalBuildFor(inspection.android, version) : null;
      const versionCode = resumed ?? (await buildAndroid(deps, worktree, logs, version, releaseSha, nextVersionCode(inspection.android, deps.nowSeconds())));
      log(`[android] ${resumed ? "resuming with internal-track" : "uploaded"} version code ${versionCode}`);
      return versionCode;
    })(),
  ]);
  if (ios.status === "rejected" || android.status === "rejected") {
    const failures = [ios, android].flatMap((outcome) => (outcome.status === "rejected" ? [(outcome.reason as Error).message] : []));
    throw new Error(buildFailureMessage(failures, worktree, logs));
  }

  const pace = { sleep: deps.sleep, log: (line: string) => log(`[ios] ${line}`) };
  if (ios.value !== null) await submitIos(deps.asc, { version, buildId: ios.value, notes: options.notes, overwriteNotes: options.overwriteNotes }, pace);
  if (android.value !== null) await promoteAndroid(deps.play, { version, versionCode: android.value, notes: options.notes }, (line) => log(`[android] ${line}`));
  await git.run(["worktree", "remove", "--force", worktree]);
  log(`released ${version} to ${options.only ? STORE_NAME[options.only] : "both stores"} from ${releaseSha.slice(0, 9)}`);
}

/** Whether `sha` is on the release remote's main, however far main has moved since it was pushed. */
async function onMain(git: Git, worktree: string, sha: string): Promise<boolean> {
  await git.run(["fetch", "--quiet", RELEASE_REMOTE, "main"], worktree);
  return git.succeeds(["merge-base", "--is-ancestor", sha, `${RELEASE_REMOTE}/main`], worktree);
}

/**
 * Commit the bump on top of main and push it straight to main. Retries a race with another push by
 * rebasing: the bump touches only mobile-version.txt and the pbxproj, so it replays cleanly.
 * The pre-push hook's iOS compile check is skipped -- the archive that follows compiles the app
 * target for real, from this exact commit.
 */
async function bumpMain(deps: ReleaseDeps, git: Git, worktree: string, version: string): Promise<string> {
  const bump = await deps.run([join(worktree, "scripts", "mobile-release.sh"), version, "--here"], { cwd: worktree, timeoutMs: 2 * MINUTE });
  if (bump.code !== 0) throw new Error(describeFailure(["mobile-release.sh"], bump));
  for (let attempt = 1; ; attempt++) {
    const sha = await git.run(["rev-parse", "HEAD"], worktree);
    const push = await deps.run(["git", "push", "--quiet", RELEASE_REMOTE, "HEAD:refs/heads/main"], {
      cwd: worktree,
      timeoutMs: 10 * MINUTE,
      env: { PREPUSH_SKIP: "ios" },
      mergeStderr: true,
    });
    if (push.code === 0) {
      const remote = (await git.run(["ls-remote", RELEASE_REMOTE, "refs/heads/main"])).split("\t")[0];
      // Another agent landing in the window after our push moves main on: the bump is still on it.
      if (remote !== sha && !(await onMain(git, worktree, sha))) throw new Error(`pushed ${sha} but ${RELEASE_REMOTE}/main is ${remote}`);
      deps.log(`main bumped to ${version} at ${sha.slice(0, 9)} (pre-push iOS compile check skipped: the archive compiles it)`);
      return sha;
    }
    if (attempt >= 3) throw new Error(describeFailure(["git", "push"], push));
    deps.log(`push raced another commit; rebasing (attempt ${attempt})`);
    await git.run(["fetch", "--quiet", RELEASE_REMOTE, "main"], worktree);
    await git.run(["rebase", "--quiet", `${RELEASE_REMOTE}/main`], worktree);
  }
}

async function logged(deps: ReleaseDeps, argv: readonly string[], cwd: string, logFile: string, prefix: string, env?: Record<string, string>): Promise<void> {
  // ONE handle and ONE write at a time. A concurrent appendFile per line reordered the log (each
  // opens the file on its own pool thread), held thousands of descriptors open over a Gradle build,
  // and a write that failed mid-build was an unhandled rejection that killed the release outright.
  const file = await deps.files.openLog(logFile);
  let written: Promise<unknown> = Promise.resolve();
  let writeFailure: Error | null = null;
  const run = deps.run(argv, {
    cwd,
    timeoutMs: 90 * MINUTE,
    mergeStderr: true,
    ...(env ? { env } : {}),
    onLine: (line) => {
      written = written.then(() => file.append(line)).catch((error: unknown) => (writeFailure ??= error instanceof Error ? error : new Error("log write failed")));
      // The iOS script prints its own ▸/✓ milestones; Gradle's task lines are too many to echo.
      if (/^\S*[▸✓✗!]/.test(line) || /BUILD (SUCCESSFUL|FAILED)|^> Task .*publish/i.test(line)) deps.log(`${prefix} ${line}`);
    },
  });
  let result: Awaited<typeof run>;
  try {
    result = await run;
  } finally {
    await written;
    await file.close();
  }
  if (writeFailure) deps.log(`${prefix} could not write ${logFile}: ${(writeFailure as Error).message}`);
  if (result.code !== 0) throw new Error(`${prefix} ${describeFailure(argv, result)} -- full log: ${logFile}`);
}

/** ios-release.sh: test, archive, upload, tag. Returns the build id from altool's Delivery UUID. */
async function buildIos(deps: ReleaseDeps, worktree: string, logs: string): Promise<string> {
  await logged(deps, [join(worktree, "scripts", "ios-release.sh")], worktree, join(logs, "ios.log"), "[ios]");
  const uploadLog = join(worktree, "ios", "build", "release", "upload.log");
  const id = deliveryUuid(await deps.files.readText(uploadLog));
  if (!id) throw new Error(`[ios] no Delivery UUID in ${uploadLog}`);
  return id;
}

/** Unit tests, signed AAB, upload to `internal`, then tag the commit it was built from. */
async function buildAndroid(deps: ReleaseDeps, worktree: string, logs: string, version: string, sha: string, versionCode: number): Promise<number> {
  const androidDir = join(worktree, "android");
  const localProperties = join(deps.repoDir, "android", "local.properties");
  if (deps.files.exists(localProperties)) await deps.files.copy(localProperties, join(androidDir, "local.properties"));
  await withAndroidSigning(deps.secrets, join(logs, "signing"), deps.files, (signing) =>
    logged(deps, ["./gradlew", "--no-daemon", ":app:testDebugUnitTest", ":app:publishReleaseBundle"], androidDir, join(logs, "android.log"), "[android]", { ...signing, KINOWO_VERSION_CODE: String(versionCode) }),
  );
  const tag = await deps.run([join(worktree, "scripts", "tag-mobile-release.sh"), "android", version, sha], { cwd: worktree, timeoutMs: 2 * MINUTE });
  if (tag.code !== 0) deps.log(`[android] ${describeFailure(["tag-mobile-release.sh"], tag)}`);
  return versionCode;
}
