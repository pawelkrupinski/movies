import { generateKeyPairSync, verify } from "node:crypto";
import { afterEach, beforeEach, describe, expect, it } from "vitest";
import { setHttpClient, type HttpClient, type HttpRequest } from "../../src/shared/http.js";
import { HttpError } from "../../src/values/failures.js";
import {
  ascApi,
  ascToken,
  playAssertion,
  playClient,
  RELEASE_SECRET_NAMES,
  secretsFromEnvironmentFirst,
  unlockingWhenLocked,
  vaultSecrets,
  VaultLockedError,
  type PlayApi,
  type Secrets,
} from "../../src/app-stores/clients.js";
import { androidReleaseState, iosReleaseState } from "../../src/mobile/stores.js";
import { readdirSync, readFileSync } from "node:fs";
import { join } from "node:path";
import type { CommandOptions, CommandResult } from "../../src/shared/exec.js";
import { dnsFailure } from "./errors.js";

const NOW_MS = 1_790_000_000_000;
const noSleep = async () => {};

function decode(part: string | undefined): Record<string, unknown> {
  return JSON.parse(Buffer.from(part ?? "", "base64url").toString("utf8")) as Record<string, unknown>;
}

describe("JWTs", () => {
  it("signs App Store Connect's ES256 as raw r||s, which Apple requires", () => {
    const { privateKey, publicKey } = generateKeyPairSync("ec", { namedCurve: "P-256" });
    const pem = privateKey.export({ type: "pkcs8", format: "pem" }).toString();
    const token = ascToken("KEY123", "issuer-1", pem, 1_790_000_000);
    const [header, claims, signature] = token.split(".");
    expect(decode(header)).toEqual({ alg: "ES256", kid: "KEY123", typ: "JWT" });
    expect(decode(claims)).toEqual({ iss: "issuer-1", iat: 1_790_000_000, exp: 1_790_001_100, aud: "appstoreconnect-v1" });
    const raw = Buffer.from(signature ?? "", "base64url");
    expect(raw).toHaveLength(64); // DER would be ~70-72 bytes and start 0x30
    expect(verify("sha256", Buffer.from(`${header}.${claims}`), { key: publicKey, dsaEncoding: "ieee-p1363" }, raw)).toBe(true);
  });

  it("signs the Play service-account assertion RS256", () => {
    const { privateKey, publicKey } = generateKeyPairSync("rsa", { modulusLength: 2048 });
    const pem = privateKey.export({ type: "pkcs8", format: "pem" }).toString();
    const assertion = playAssertion({ client_email: "sa@x.iam", private_key: pem, token_uri: "https://oauth2.example/token" }, 1_790_000_000);
    const [header, claims, signature] = assertion.split(".");
    expect(decode(header)).toEqual({ alg: "RS256", typ: "JWT" });
    expect(decode(claims)).toMatchObject({ iss: "sa@x.iam", aud: "https://oauth2.example/token", exp: 1_790_003_600 });
    expect(verify("sha256", Buffer.from(`${header}.${claims}`), publicKey, Buffer.from(signature ?? "", "base64url"))).toBe(true);
  });
});

describe("iOS release state", () => {
  const version = (versionString: string, appStoreState: string, createdDate: string) => ({ attributes: { versionString, appStoreState, createdDate } });

  it("takes READY_FOR_SALE as live and the newer submission as pending, ordering by date itself", async () => {
    const state = await iosReleaseState(async () => ({
      data: [version("2.0.6", "READY_FOR_SALE", "2026-09-01"), version("2.0.8", "WAITING_FOR_REVIEW", "2026-09-20"), version("2.0.5", "REPLACED_WITH_NEW_VERSION", "2026-08-01")],
    }), noSleep);
    expect(state).toEqual({ error: null, liveVersion: "2.0.6", liveExtra: "READY_FOR_SALE", pending: { version: "2.0.8", state: "WAITING_FOR_REVIEW" } });
  });

  it("reports nothing live and nothing pending for an empty version list", async () => {
    const state = await iosReleaseState(async () => ({ data: [] }), noSleep);
    expect(state).toEqual({ error: null, liveVersion: null, liveExtra: null, pending: null });
  });

  it("takes a first submission with nothing yet for sale as pending, with nothing live", async () => {
    const state = await iosReleaseState(async () => ({ data: [version("1.0.0", "WAITING_FOR_REVIEW", "2026-09-01")] }), noSleep);
    expect(state).toEqual({ error: null, liveVersion: null, liveExtra: null, pending: { version: "1.0.0", state: "WAITING_FOR_REVIEW" } });
  });

  it("names no pending version when the newest is the one for sale", async () => {
    const state = await iosReleaseState(async () => ({
      data: [version("2.0.5", "REPLACED_WITH_NEW_VERSION", "2026-08-01"), version("2.0.6", "READY_FOR_SALE", "2026-09-01")],
    }), noSleep);
    expect(state).toEqual({ error: null, liveVersion: "2.0.6", liveExtra: "READY_FOR_SALE", pending: null });
  });

  it("reads a version missing its string, state and date as nulls, sorted last", async () => {
    const state = await iosReleaseState(async () => ({ data: [{ attributes: {} }, version("2.0.6", "READY_FOR_SALE", "2026-09-01")] }), noSleep);
    expect(state).toEqual({ error: null, liveVersion: "2.0.6", liveExtra: "READY_FOR_SALE", pending: null });
    const alone = await iosReleaseState(async () => ({ data: [{ attributes: {} }] }), noSleep);
    expect(alone).toEqual({ error: null, liveVersion: null, liveExtra: null, pending: { version: null, state: null } });
  });

  it("reports an answer without the version list as an error, never as nothing live", async () => {
    const state = await iosReleaseState(async () => ({ errors: [{ status: "500" }] }), noSleep);
    expect(state).toEqual({ error: "App Store Connect answered without a version list", networkError: false });
  });

  it("retries a DNS failure and recovers", async () => {
    let calls = 0;
    const state = await iosReleaseState(async () => {
      if (++calls < 2) throw dnsFailure();
      return { data: [version("2.0.7", "READY_FOR_SALE", "2026-09-01")] };
    }, noSleep);
    expect(calls).toBe(2);
    expect(state).toMatchObject({ liveVersion: "2.0.7", pending: null });
  });

  it("reports a persistent DNS failure as a network error", async () => {
    const state = await iosReleaseState(async () => {
      throw dnsFailure();
    }, noSleep);
    expect(state).toMatchObject({ networkError: true });
    expect(state.error).toContain("ENOTFOUND");
  });

  it("does not retry an auth failure, nor call it a network error", async () => {
    let calls = 0;
    const state = await iosReleaseState(async () => {
      calls++;
      throw new HttpError("https://x", 401, "Unauthorized");
    }, noSleep);
    expect(calls).toBe(1);
    expect(state).toMatchObject({ networkError: false });
  });
});

describe("Android release state", () => {
  const play = (token: () => Promise<string>, releases: unknown[]): PlayApi => ({
    token,
    send: async () => ({ id: "edit-1" }),
    get: async () => ({ releases }),
  });

  it("retries across the whole token → edit → track sequence", async () => {
    const calls: string[] = [];
    const state = await androidReleaseState(play(async () => {
      calls.push("token");
      if (calls.length < 2) throw dnsFailure();
      return "tok";
    }, [{ status: "completed", name: "2.0.6", versionCodes: ["309"] }]), noSleep);
    expect(calls).toEqual(["token", "token"]);
    expect(state).toEqual({ error: null, liveVersion: "2.0.6", liveExtra: "309", pending: null });
  });

  it("names a newer release still rolling out as pending", async () => {
    const state = await androidReleaseState(play(async () => "tok", [
      { status: "inProgress", name: "2.0.7", versionCodes: ["310"] },
      { status: "completed", name: "2.0.6", versionCodes: ["309"] },
    ]), noSleep);
    expect(state).toMatchObject({ liveVersion: "2.0.6", pending: { version: "2.0.7", state: "inProgress" } });
  });

  it("reports nothing live and nothing pending for a track without releases", async () => {
    const empty = { error: null, liveVersion: null, liveExtra: null, pending: null };
    expect(await androidReleaseState(play(async () => "tok", []), noSleep)).toEqual(empty);
    const noList: PlayApi = { token: async () => "tok", send: async () => ({ id: "edit-1" }), get: async () => ({}) };
    expect(await androidReleaseState(noList, noSleep)).toEqual(empty);
  });

  it("takes a first rollout with nothing completed as pending, with nothing live", async () => {
    const state = await androidReleaseState(play(async () => "tok", [{ status: "inProgress", name: "1.0.0", versionCodes: ["1"] }]), noSleep);
    expect(state).toEqual({ error: null, liveVersion: null, liveExtra: null, pending: { version: "1.0.0", state: "inProgress" } });
  });

  it("reads a release missing its name, status or version codes as nulls and no codes", async () => {
    const state = await androidReleaseState(play(async () => "tok", [{}, { status: "completed" }]), noSleep);
    expect(state).toEqual({ error: null, liveVersion: null, liveExtra: "", pending: { version: null, state: null } });
  });

  it("reports a persistent DNS failure as a network error", async () => {
    const state = await androidReleaseState(play(async () => {
      throw dnsFailure();
    }, []), noSleep);
    expect(state).toMatchObject({ networkError: true });
  });
});

describe("the real clients, over a fake HTTP client", () => {
  let restore: HttpClient;
  let requests: { url: string; init: HttpRequest }[];
  beforeEach(() => {
    requests = [];
  });
  afterEach(() => {
    setHttpClient(restore);
  });
  const answer = (routes: Record<string, [number, unknown]>) => {
    restore = setHttpClient(async (url, init) => {
      requests.push({ url, init });
      const [status, body] = routes[url] ?? [404, { error: "no route" }];
      return { status, headers: new Headers(), body: JSON.stringify(body) };
    });
  };

  /** A vault holding `values`; every other name, or any name while `locked`, refuses. */
  const vault = (values: Record<string, string>, locked = false): Secrets => async (name) => {
    if (locked) throw new VaultLockedError(name);
    const value = values[name];
    if (value === undefined) throw new Error(`${name} is not in the vault`);
    return value;
  };
  const ecPem = () => generateKeyPairSync("ec", { namedCurve: "P-256" }).privateKey.export({ type: "pkcs8", format: "pem" }).toString();

  it("signs an App Store Connect request with the key from the vault", async () => {
    answer({ "https://api.appstoreconnect.apple.com/v1/x": [200, { ok: 1 }] });
    const secrets = vault({ APP_STORE_KEY_ID: "KEY1", APP_STORE_ISSUER_ID: "iss", APP_STORE_KEY_P8: ecPem() });
    expect(await ascApi(secrets, () => NOW_MS).get("/v1/x")).toEqual({ ok: 1 });
    const token = requests[0]?.init.headers?.Authorization?.replace("Bearer ", "") ?? "";
    expect(decode(token.split(".")[0])).toMatchObject({ kid: "KEY1" });
    expect(decode(token.split(".")[1])).toMatchObject({ iss: "iss", iat: 1_790_000_000 });
  });

  it("a locked vault is its own state, not a network error, and says how to unlock it", async () => {
    const state = await iosReleaseState(ascApi(vault({}, true), () => NOW_MS).get, noSleep);
    expect(requests).toHaveLength(0);
    expect(state).toMatchObject({ networkError: false, vaultLocked: true });
    expect(state.error).toContain("Touch ID");
  });

  it("a 401 from Apple is reported, not retried", async () => {
    answer({ "https://api.appstoreconnect.apple.com/v1/apps/6792566321/appStoreVersions?limit=10": [401, { errors: ["NOT_AUTHORIZED"] }] });
    const secrets = vault({ APP_STORE_KEY_ID: "KEY1", APP_STORE_ISSUER_ID: "iss", APP_STORE_KEY_P8: ecPem() });
    const state = await iosReleaseState(ascApi(secrets, () => NOW_MS).get, noSleep);
    expect(requests).toHaveLength(1);
    expect(state).toMatchObject({ networkError: false });
    expect(state.error).toContain("HTTP 401");
  });

  it("reads Play's production track through an edit it never commits, with the service account from the vault", async () => {
    const { privateKey } = generateKeyPairSync("rsa", { modulusLength: 2048 });
    const secrets = vault({ PLAY_SERVICE_ACCOUNT_JSON: JSON.stringify({
      client_email: "sa@x.iam", private_key: privateKey.export({ type: "pkcs8", format: "pem" }), token_uri: "https://oauth2.example/token",
    }) });
    const base = "https://androidpublisher.googleapis.com/androidpublisher/v3/applications/net.pawel.kinowo";
    answer({
      "https://oauth2.example/token": [200, { access_token: "tok" }],
      [`${base}/edits`]: [200, { id: "e1" }],
      [`${base}/edits/e1/tracks/production`]: [200, { releases: [{ status: "completed", name: "2.0.9", versionCodes: ["312", "313"] }] }],
    });
    const state = await androidReleaseState(playClient(secrets, () => NOW_MS), noSleep);
    expect(state).toEqual({ error: null, liveVersion: "2.0.9", liveExtra: "312,313", pending: null });
    expect(requests.map(({ url, init }) => `${init.method ?? "GET"} ${url}`)).toEqual([
      "POST https://oauth2.example/token",
      `POST ${base}/edits`,
      `GET ${base}/edits/e1/tracks/production`,
    ]);
    expect(requests[0]?.init.body).toMatch(/^grant_type=urn:ietf:params:oauth:grant-type:jwt-bearer&assertion=[\w-]+\.[\w-]+\.[\w-]+$/);
    expect(requests[1]?.init.headers).toEqual({ Authorization: "Bearer tok" });
    // Nothing ever commits the edit.
    expect(requests.some(({ url }) => url.includes(":commit"))).toBe(false);
  });

  it("a locked vault on the Play side is the same unlockable state", async () => {
    const state = await androidReleaseState(playClient(vault({}, true), () => NOW_MS), noSleep);
    expect(requests).toHaveLength(0);
    expect(state).toMatchObject({ networkError: false, vaultLocked: true });
  });
});

describe("the Touch ID vault CLI", () => {
  const run = (results: Record<string, Partial<CommandResult>>) => {
    const argvs: string[] = [];
    const exec = async (argv: readonly string[], _options: CommandOptions): Promise<CommandResult> => {
      argvs.push(argv.join(" "));
      return { code: 0, stdout: "", stderr: "", timedOut: false, ...results[argv.slice(1).join(" ")] };
    };
    return { argvs, exec };
  };

  it("reads a secret from the movies namespace, trimmed", async () => {
    const { argvs, exec } = run({ "get movies APP_STORE_KEY_ID": { stdout: "KEY1\n" } });
    expect(await vaultSecrets(exec, "/bin/secrets").get("APP_STORE_KEY_ID")).toBe("KEY1");
    expect(argvs).toEqual(["/bin/secrets get movies APP_STORE_KEY_ID"]);
  });

  it("turns the CLI's locked answer into VaultLockedError", async () => {
    const { exec } = run({ "get movies X": { code: 1, stderr: "Error: locked — run `secrets unlock movies`" } });
    await expect(vaultSecrets(exec, "/bin/secrets").get("X")).rejects.toBeInstanceOf(VaultLockedError);
  });

  it("any other failure is an ordinary error, naming the secret", async () => {
    const { exec } = run({ "get movies X": { code: 1, stderr: "Error: no such key" } });
    const failure = vaultSecrets(exec, "/bin/secrets").get("X");
    await expect(failure).rejects.not.toBeInstanceOf(VaultLockedError);
    await expect(failure).rejects.toThrow(/X.*no such key/);
  });

  it("unlocks the movies namespace for this process, and reports a refused prompt", async () => {
    const ok = run({});
    await vaultSecrets(ok.exec, "/bin/secrets").unlock();
    expect(ok.argvs).toEqual(["/bin/secrets unlock movies"]);
    const refused = run({ "unlock movies": { code: 1, stderr: "Error: Touch ID cancelled" } });
    await expect(vaultSecrets(refused.exec, "/bin/secrets").unlock()).rejects.toThrow(/cancelled/);
  });
});

describe("an interactive run over a locked vault", () => {
  const lockedUntilUnlocked = (unlockError?: Error) => {
    const calls: string[] = [];
    let unlocked = false;
    const vault = {
      get: async (name: string) => {
        calls.push(`get ${name}`);
        if (!unlocked) throw new VaultLockedError(name);
        return `vault:${name}`;
      },
      unlock: async () => {
        calls.push("unlock");
        if (unlockError) throw unlockError;
        unlocked = true;
      },
    };
    return { calls, vault };
  };

  it("asks for Touch ID once, then reads every secret", async () => {
    const { calls, vault } = lockedUntilUnlocked();
    const secrets = unlockingWhenLocked(vault);
    expect(await secrets("KINOWO_RELEASE_KEYSTORE_BASE64")).toBe("vault:KINOWO_RELEASE_KEYSTORE_BASE64");
    expect(await secrets("KINOWO_RELEASE_KEY_ALIAS")).toBe("vault:KINOWO_RELEASE_KEY_ALIAS");
    expect(calls).toEqual(["get KINOWO_RELEASE_KEYSTORE_BASE64", "unlock", "get KINOWO_RELEASE_KEYSTORE_BASE64", "get KINOWO_RELEASE_KEY_ALIAS"]);
  });

  it("a refused prompt fails the read, naming why", async () => {
    const { vault } = lockedUntilUnlocked(new Error("Touch ID cancelled"));
    await expect(unlockingWhenLocked(vault)("X")).rejects.toThrow(/cancelled/);
  });

  it("any other vault failure is not an unlock", async () => {
    const calls: string[] = [];
    const vault = { get: async () => { throw new Error("no such key"); }, unlock: async () => { calls.push("unlock"); } };
    await expect(unlockingWhenLocked(vault)("X")).rejects.toThrow(/no such key/);
    expect(calls).toEqual([]);
  });
});

describe("secrets handed to the release script", () => {
  it("takes a secret from the environment when it is there, and asks the vault only otherwise", async () => {
    const asked: string[] = [];
    const vault: Secrets = async (name) => {
      asked.push(name);
      return `vault:${name}`;
    };
    const secrets = secretsFromEnvironmentFirst({ APP_STORE_KEY_ID: "KEY1", EMPTY: "" }, vault);
    expect(await secrets("APP_STORE_KEY_ID")).toBe("KEY1");
    expect(await secrets("EMPTY")).toBe("vault:EMPTY");
    expect(await secrets("PLAY_SERVICE_ACCOUNT_JSON")).toBe("vault:PLAY_SERVICE_ACCOUNT_JSON");
    expect(asked).toEqual(["EMPTY", "PLAY_SERVICE_ACCOUNT_JSON"]);
  });

  it("names every secret the lane and the iOS script read, so none is left to a locked vault", () => {
    const root = join(import.meta.dirname, "..", "..");
    const sources = (dir: string): string[] => readdirSync(dir, { withFileTypes: true }).flatMap((entry) =>
      entry.isDirectory() ? sources(join(dir, entry.name)) : entry.name.endsWith(".ts") ? [join(dir, entry.name)] : []);
    const read = new Set<string>();
    for (const file of sources(join(root, "src"))) for (const match of readFileSync(file, "utf8").matchAll(/secrets\("([A-Z0-9_]+)"\)/g)) read.add(match[1] ?? "");
    for (const match of readFileSync(join(root, "..", "..", "scripts", "app-store-credentials.sh"), "utf8").matchAll(/vault_get ([A-Z0-9_]+)/g)) read.add(match[1] ?? "");
    expect(read.size).toBeGreaterThan(5);
    expect([...read].sort()).toEqual([...RELEASE_SECRET_NAMES].sort());
  });
});
