import { createFleetPage } from "./fleet.js";
import { createLiveMobilePage } from "mobile-tools/mobile/production";
import { KINOWO } from "./mobile-project.js";
import type { Executor } from "./shared/exec.js";
import type { HttpClient } from "./shared/http.js";
import type { ServedPage } from "./shared/page.js";
import { WakeDetector } from "./wake.js";

/** The composition root: the one place sources are built and handed to the pages. The first page
 * is also what `/` redirects to. */
export function createPages(run: Executor, http: HttpClient): ServedPage[] {
  const wake = new WakeDetector();
  const pages: ServedPage[] = [createFleetPage(wake), createLiveMobilePage({ project: KINOWO, wake, run, http })];
  const [first] = pages;
  if (first) {
    // The wake detector is shared, so it starts and stops with the process, not with either page.
    const start = first.start.bind(first);
    const stop = first.stop.bind(first);
    first.start = async () => {
      wake.start();
      await start();
    };
    first.stop = () => {
      stop();
      wake.stop();
    };
  }
  return pages;
}
