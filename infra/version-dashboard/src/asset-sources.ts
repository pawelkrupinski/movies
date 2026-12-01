import { join } from "node:path";
import type { Page } from "./shared/page.js";

/** One served asset: its name, content type and where its body comes from. */
export interface AssetSource {
  readonly name: string;
  readonly type: string;
  readonly from: { readonly file: string } | { readonly bundle: Page<unknown> };
}

/** The shared stylesheet and each page's script and stylesheet, as what to read or build. */
export function assetSources(pages: readonly Page<unknown>[], root: string): AssetSource[] {
  const sources: AssetSource[] = [{ name: "styles.css", type: "text/css", from: { file: join(root, "web", "styles.css") } }];
  for (const page of pages) {
    sources.push({ name: `${page.name}.js`, type: "text/javascript", from: { bundle: page } });
    if (page.stylesheet) sources.push({ name: `${page.name}.css`, type: "text/css", from: { file: page.stylesheet } });
  }
  return sources;
}
