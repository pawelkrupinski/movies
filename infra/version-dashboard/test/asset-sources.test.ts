import { describe, expect, it } from "vitest";
import { assetSources } from "../src/asset-sources.js";
import type { ServedPage } from "../src/shared/page.js";

const page = (name: string, stylesheet?: string) => ({ name, ...(stylesheet ? { stylesheet } : {}) }) as unknown as ServedPage;

describe("assetSources", () => {
  it("lists the shared stylesheet, then each page's script and its own stylesheet when it has one", () => {
    const fleet = page("fleet");
    const mobile = page("mobile", "/src/mobile.css");
    expect(assetSources([fleet, mobile], "/root")).toEqual([
      { name: "styles.css", type: "text/css", from: { file: "/root/web/styles.css" } },
      { name: "fleet.js", type: "text/javascript", from: { bundle: fleet } },
      { name: "mobile.js", type: "text/javascript", from: { bundle: mobile } },
      { name: "mobile.css", type: "text/css", from: { file: "/src/mobile.css" } },
    ]);
  });
});
