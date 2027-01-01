/** What Kinowo's mobile config has to agree with in this repository; the page and lane are tested in mobile-tools. */
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import { secretNames } from "mobile-tools/config";
import { nodeFiles } from "mobile-tools/host/files";
import { androidSigningEnv } from "mobile-tools/mobile-release/signing";
import { KINOWO } from "../src/mobile-project.js";

const REPO = join(import.meta.dirname, "..", "..", "..");
/** android/app's build script with every script it applies (`apply(from = "x.gradle.kts")`), as one text. */
function androidAppGradle(): string {
  const app = join(REPO, "android", "app");
  const main = readFileSync(join(app, "build.gradle.kts"), "utf8");
  const applied = [...main.matchAll(/apply\(from = "([^"]+)"\)/g)].map((match) => readFileSync(join(app, match[1] ?? ""), "utf8"));
  return [main, ...applied].join("\n");
}

describe("android/app/build.gradle.kts signs from the vault only", () => {
  const gradle = androidAppGradle();

  it("reads every env var the vault route exports", async () => {
    const dir = mkdtempSync(join(tmpdir(), "android-signing-"));
    try {
      const names = Object.keys(await androidSigningEnv({ project: KINOWO, secrets: async () => "eA==", files: nodeFiles }, join(dir, "signing")));
      expect(names).toHaveLength(5);
      expect(names.filter((name) => !gradle.includes(`"${name}"`))).toEqual([]);
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });

  it("reads no signing or Play credentials file of its own", () => {
    const fallback = /keystore\.properties|play-credentials\.json/;
    expect(fallback.test('val f = rootProject.file("keystore.properties")')).toBe(true);
    expect(gradle.split("\n").filter((line) => fallback.test(line))).toEqual([]);
  });
});

describe("the vault keys", () => {
  it("cover every one scripts/app-store-credentials.sh reads, so none is left to a locked vault", () => {
    const script = readFileSync(join(REPO, "scripts", "app-store-credentials.sh"), "utf8");
    const read = [...script.matchAll(/vault_get ([A-Z0-9_]+)/g)].map((match) => match[1] ?? "");
    expect(read.length).toBeGreaterThan(2);
    expect(read.filter((name) => !secretNames(KINOWO).includes(name))).toEqual([]);
    expect(script).toContain(`get ${KINOWO.vault.namespace} "$1"`);
  });
});
