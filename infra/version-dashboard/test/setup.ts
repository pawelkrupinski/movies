import { setExecutor as setFleetExecutor } from "fleetkit/exec";
import { setHttpClient as setFleetHttpClient } from "fleetkit/http";
import { isolateGitEnvironment } from "./git-isolation.js";

// The throwaway repositories some suites build with real git must never reach the repository this
// checkout shares with every other worktree; see git-isolation.ts.
isolateGitEnvironment(process.env);

// No test may reach a real host, cluster, registry or GitHub: a stray ssh from a test could run
// `switch-to-configuration` on a production machine. The dashboard's own code takes its command
// runner and HTTP client as parameters, so a test builds the fake it needs (or, for real git against
// a throwaway repository, `createCommandRunner()`); only the fleet page's fleetkit keeps process-wide
// ones, refused here.
setFleetExecutor(async (argv) => {
  throw new Error(`test tried to run a real command: ${argv.join(" ")}`);
});
setFleetHttpClient(async (url) => {
  throw new Error(`test tried to reach the network: ${url}`);
});
