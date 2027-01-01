import { execFileSync } from "node:child_process";
import { existsSync } from "node:fs";
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import { INFRA_DIR } from "../src/shared/config.js";

const PACKAGE = join(import.meta.dirname, "../node_modules/fleetkit/rolling-reboot");
const READ = `
import json, sys
sys.path.insert(0, sys.argv[1])
import rolling_reboot
p = rolling_reboot.load_profile(sys.argv[2])
print(json.dumps([p.name, p.ssh_user, p.lock_name, p.address_option, p.expected_alerts, sorted(p.accepted_outages)]))
`;

/** infra/bin/rolling_reboot_profile.py loads in the pinned fleetkit, whose own suite proves what each setting does. */
describe("the rolling reboot's profile", () => {
  it("is this fleet: root at its public addresses, outages accepted only for hosts it has", () => {
    const profile = JSON.parse(execFileSync("python3", ["-B", "-c", READ, PACKAGE, join(INFRA_DIR, "bin/rolling_reboot_profile.py")], { encoding: "utf8" }));
    expect(profile).toEqual(["movies", "root", "rolling-reboot-movies.lock", "cfg.fleet.publicAddress", ["HostRecentlyRebooted"], expect.any(Array)]);
    const accepted = profile.at(-1) as string[];
    expect(accepted.length).toBeGreaterThan(0);
    expect(accepted.filter((host) => !existsSync(join(INFRA_DIR, "nix/hosts", host)))).toEqual([]);
  });
});
