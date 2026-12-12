/**
 * The App Store Connect and Google Play Developer API clients, and the Touch ID vault their keys are
 * read from: the /mobile page reads each store's live state through them, and the release lane
 * (src/mobile-release) ships through them.
 */
import { createPrivateKey, sign } from "node:crypto";
import { homedir } from "node:os";
import { join } from "node:path";
import type { Executor } from "../shared/exec.js";
import type { HttpClient, HttpRequest } from "../shared/http.js";
import { explainUnlockFailure } from "../host/binary-watch.js";
import { systemClock, systemExecutable, systemFileExists } from "../host/system.js";
import { withNetworkRetries } from "./network.js";

export const IOS_APP_ID = "6792566321";
export const ANDROID_PACKAGE = "net.pawel.kinowo";
export const ASC_BASE = "https://api.appstoreconnect.apple.com";
export const PLAY_BASE = `https://androidpublisher.googleapis.com/androidpublisher/v3/applications/${ANDROID_PACKAGE}`;
export const SECRETS_BIN = join(homedir(), ".local", "bin", "secrets");
const REQUEST_TIMEOUT_MS = 20_000;

/** One secret by name from the Touch ID vault; rejects with VaultLockedError while the vault is locked for this process. */
export type Secrets = (name: string) => Promise<string>;

/** The vault answered "locked": this process (its session anchor) has not been granted the namespace. */
export class VaultLockedError extends Error {
  constructor(name: string) {
    super(`${name}: the Touch ID vault is locked for this process`);
  }
}

export const VAULT_NAMESPACE = "movies";

/**
 * Every vault key the release lane reads (here, in src/mobile-release and in
 * scripts/app-store-credentials.sh; a test keeps the list whole). The /mobile page starts the lane
 * under `secrets run` with exactly these: the vault pins an unlock to the process that asked, so
 * only the dashboard, unlocked by its own Touch ID, can read them -- the lane's own `get` is locked.
 */
export const RELEASE_SECRET_NAMES = [
  "APP_STORE_KEY_ID",
  "APP_STORE_ISSUER_ID",
  "APP_STORE_KEY_P8",
  "PLAY_SERVICE_ACCOUNT_JSON",
  "KINOWO_RELEASE_KEYSTORE_BASE64",
  "KINOWO_RELEASE_STORE_PASSWORD",
  "KINOWO_RELEASE_KEY_ALIAS",
  "KINOWO_RELEASE_KEY_PASSWORD",
] as const;

/** A secret handed in through the environment (`secrets run`) wins; the vault is asked only for the rest. */
export function secretsFromEnvironmentFirst(environment: Readonly<Record<string, string | undefined>>, vault: Secrets): Secrets {
  return async (name) => environment[name] || vault(name);
}
const VAULT_TIMEOUT_MS = 10_000;
/** Long enough for a person to notice the Touch ID dialog and touch the sensor. */
const UNLOCK_TIMEOUT_MS = 120_000;

/**
 * The Touch ID vault (~/projects/secrets) through its CLI -- where the App Store Connect key lives
 * since .env.local was retired. The vault pins an unlock to the asking process, so the always-on
 * dashboard has an unlock of its own (`unlock`, behind the page's button) that lasts while it runs;
 * a release run from a terminal or Claude session uses that session's.
 */
export function vaultSecrets(
  exec: Executor,
  bin: string = SECRETS_BIN,
  nodeBinaryGone: () => boolean = () => !systemFileExists(systemExecutable()),
): { readonly get: Secrets; readonly unlock: () => Promise<void> } {
  const get: Secrets = async (name) => {
    const result = await exec([bin, "get", VAULT_NAMESPACE, name], { timeoutMs: VAULT_TIMEOUT_MS });
    if (result.code === 0) return result.stdout.trim();
    if (/locked/i.test(result.stderr)) throw new VaultLockedError(name);
    throw new Error(`could not read ${name} from the vault: ${result.stderr.trim() || `exit ${String(result.code)}`}`);
  };
  const unlock = async () => {
    const result = await exec([bin, "unlock", VAULT_NAMESPACE], { timeoutMs: UNLOCK_TIMEOUT_MS });
    if (result.code === 0) return;
    const message = result.stderr.trim() || (result.timedOut ? "Touch ID prompt timed out" : `exit ${String(result.code)}`);
    throw new Error(explainUnlockFailure(message, nodeBinaryGone()));
  };
  return { get, unlock };
}

/**
 * For a run with a person at the machine (`scripts/android-signed`, from a terminal or the DevPanel):
 * a locked vault asks for Touch ID once, then reads again. The unlock and every later read come from
 * this same process, so the grant covers them all, and ends when the process exits.
 */
export function unlockingWhenLocked(vault: { readonly get: Secrets; readonly unlock: () => Promise<void> }): Secrets {
  let unlocking: Promise<void> | undefined;
  return async (name) => {
    try {
      return await vault.get(name);
    } catch (error) {
      if (!(error instanceof VaultLockedError)) throw error;
      unlocking ??= vault.unlock();
      await unlocking;
      return vault.get(name);
    }
  };
}

export type Sleep = (ms: number) => Promise<void>;

/** The parsed JSON answer; null for an empty 2xx body (a 204 relationship PATCH, a Play edit DELETE). */
async function requestJson(http: HttpClient, url: string, init: Omit<HttpRequest, "timeoutMs">): Promise<unknown> {
  const response = await http(url, { ...init, timeoutMs: REQUEST_TIMEOUT_MS });
  return response.body.trim() ? (JSON.parse(response.body) as unknown) : null;
}

/** The headers and body for a JSON write, or neither for a bodiless call. */
function jsonBody(body: unknown): Pick<HttpRequest, "headers" | "body"> {
  return body === undefined ? {} : { headers: { "Content-Type": "application/json" }, body: JSON.stringify(body) };
}

const b64u = (data: string | Buffer): string => Buffer.from(data).toString("base64url");

/**
 * A ~18-minute ES256 JWT for App Store Connect. `ieee-p1363` makes node emit the raw r||s (32 bytes
 * each) Apple requires -- the default DER encoding is rejected outright.
 */
export function ascToken(keyId: string, issuerId: string, pem: string, nowSeconds: number): string {
  const header = b64u(JSON.stringify({ alg: "ES256", kid: keyId, typ: "JWT" }));
  const claims = b64u(JSON.stringify({ iss: issuerId, iat: nowSeconds, exp: nowSeconds + 1100, aud: "appstoreconnect-v1" }));
  const input = `${header}.${claims}`;
  const signature = sign("sha256", Buffer.from(input), { key: createPrivateKey(pem), dsaEncoding: "ieee-p1363" });
  return `${input}.${b64u(signature)}`;
}

export type HttpMethod = "GET" | "POST" | "PUT" | "PATCH" | "DELETE";

/** App Store Connect: reads for the dashboard, writes for the release lane (src/mobile-release). */
export interface AscApi {
  readonly get: (path: string) => Promise<unknown>;
  readonly send: (method: HttpMethod, path: string, body?: unknown) => Promise<unknown>;
}

/**
 * `asc` with its READS retried through a transient network failure: a release polls Apple for up to
 * half an hour while a build processes, and one DNS or ECONNRESET blip there aborted the whole
 * release after the upload. Writes are NOT retried -- a request that timed out may have landed, and
 * creating a version or a review submission twice is not a blip.
 */
export function retryingReads(asc: AscApi, sleep: Sleep): AscApi {
  return { get: (path) => withNetworkRetries(() => asc.get(path), sleep), send: asc.send };
}

/** App Store Connect, signing a fresh token per call from the key in the Touch ID vault. */
export function ascApi(secrets: Secrets, http: HttpClient, now: () => number = systemClock): AscApi {
  const send = async (method: HttpMethod, path: string, body?: unknown) => {
    const keyId = await secrets("APP_STORE_KEY_ID");
    const issuerId = await secrets("APP_STORE_ISSUER_ID");
    const pem = await secrets("APP_STORE_KEY_P8");
    const token = ascToken(keyId, issuerId, pem, Math.floor(now() / 1000));
    const { headers, body: payload } = jsonBody(body);
    return requestJson(http, `${ASC_BASE}${path}`, { method, headers: { Authorization: `Bearer ${token}`, ...headers }, body: payload });
  };
  return { get: (path) => send("GET", path), send };
}
/** A release as a Play track lists it. */
export interface PlayRelease {
  readonly name?: string;
  readonly status?: string;
  readonly versionCodes?: readonly string[];
}

/** One Play track, as an edit reads it. */
export interface PlayTrack {
  readonly track: string;
  readonly releases?: readonly PlayRelease[];
}

export interface PlayApi {
  token(): Promise<string>;
  get(path: string, token: string): Promise<unknown>;
  send(method: HttpMethod, path: string, token: string, body?: unknown): Promise<unknown>;
}

interface PlayCredentials {
  readonly client_email: string;
  readonly private_key: string;
  readonly token_uri: string;
}

/** The service-account assertion Google exchanges for an access token (RS256). */
export function playAssertion(credentials: PlayCredentials, nowSeconds: number): string {
  const header = b64u(JSON.stringify({ alg: "RS256", typ: "JWT" }));
  const claims = b64u(JSON.stringify({
    iss: credentials.client_email,
    scope: "https://www.googleapis.com/auth/androidpublisher",
    aud: credentials.token_uri,
    iat: nowSeconds,
    exp: nowSeconds + 3600,
  }));
  const input = `${header}.${claims}`;
  return `${input}.${b64u(sign("sha256", Buffer.from(input), createPrivateKey(credentials.private_key)))}`;
}

/** A bodiless POST (opening an edit, committing one) still sends "" -- Google 411s a POST with no Content-Length. */
export function playPayload(method: string, payload: string | undefined): string | undefined {
  return payload ?? (method === "POST" ? "" : undefined);
}

/** The Play Developer API through the service account in the Touch ID vault (PLAY_SERVICE_ACCOUNT_JSON). */
export function playClient(secrets: Secrets, http: HttpClient, now: () => number = systemClock): PlayApi {
  const auth = (token: string) => ({ Authorization: `Bearer ${token}` });
  return {
    async token() {
      const credentials = JSON.parse(await secrets("PLAY_SERVICE_ACCOUNT_JSON")) as PlayCredentials;
      const assertion = playAssertion(credentials, Math.floor(now() / 1000));
      const answer = (await requestJson(http, credentials.token_uri, {
        method: "POST",
        headers: { "Content-Type": "application/x-www-form-urlencoded" },
        body: `grant_type=urn:ietf:params:oauth:grant-type:jwt-bearer&assertion=${assertion}`,
      })) as { access_token?: string };
      if (!answer.access_token) throw new Error("the token endpoint answered without an access_token");
      return answer.access_token;
    },
    get: (path, token) => requestJson(http, `${PLAY_BASE}${path}`, { headers: auth(token) }),
    send: (method, path, token, body) => {
      const { headers, body: payload } = jsonBody(body);
      return requestJson(http, `${PLAY_BASE}${path}`, { method, headers: { ...auth(token), ...headers }, body: playPayload(method, payload) });
    },
  };
}
