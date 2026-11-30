import Fastify, { type FastifyInstance, type FastifyReply, type FastifyRequest } from "fastify";
import { build } from "esbuild";
import { readFile } from "node:fs/promises";
import { join } from "node:path";
import { Autodeploy } from "./autodeploy.js";
import { autodeploy as autodeployOn, HOST, port, ROOT } from "./shared/config.js";
import { watchOwnBinary } from "./host/binary-watch.js";
import { systemClock, systemEnvironment, systemEvery, systemExecutable, systemFileExists } from "./host/system.js";
import { killRunningCommands as killFleetCommands } from "fleetkit/exec";
import { killRunningCommands, runCommand } from "./shared/exec.js";
import { readTextOrEmpty, watchTree } from "./host/files.js";
import { drain, isDraining, runningWork } from "./lifecycle.js";
import { isLocalHost, isOwnOriginWrite } from "./local-host.js";
import type { Page } from "./shared/page.js";
import { createPages } from "./pages.js";
import { shell } from "./shell.js";

const HEARTBEAT_MS = 15_000;

/** A page's script is its own (fleetkit's fleet page names one) or `web/<name>.ts`. */
async function bundle(page: Page<unknown>): Promise<string> {
  const result = await build({
    entryPoints: [page.script ?? join(ROOT, "web", `${page.name}.ts`)],
    bundle: true,
    format: "esm",
    target: "es2022",
    write: false,
    sourcemap: "inline",
  });
  return result.outputFiles[0]?.text ?? "";
}

function streamSnapshots(page: Page<unknown>, request: FastifyRequest, reply: FastifyReply): void {
  reply.hijack();
  const out = reply.raw;
  out.writeHead(200, {
    "Content-Type": "text/event-stream",
    "Cache-Control": "no-store",
    Connection: "keep-alive",
  });
  const send = (snapshot: unknown) => out.write(`event: snapshot\ndata: ${JSON.stringify(snapshot)}\n\n`);
  send(page.store.get());
  const unsubscribe = page.store.subscribe(send);
  const heartbeat = setInterval(() => out.write(`: ${systemClock()}\n\n`), HEARTBEAT_MS);
  request.raw.on("close", () => {
    clearInterval(heartbeat);
    unsubscribe();
  });
}

/** Answers only this Mac's own browser, takes writes only from its own pages, and caches nothing. */
function guardRequests(app: FastifyInstance, listenPort: number): void {
  app.addHook("onRequest", async (request, reply) => {
    if (!isLocalHost(request.headers.host, listenPort)) return reply.code(421).send("this dashboard answers only http://127.0.0.1 and http://localhost");
    const fetchSite = request.headers["sec-fetch-site"];
    if (!isOwnOriginWrite(request.method, request.headers.origin, typeof fetchSite === "string" ? fetchSite : undefined, listenPort))
      return reply.code(403).send("this dashboard accepts writes only from its own pages");
  });
  // NO-STORE ON EVERYTHING. The log endpoint is polled with an increasing offset; a cached answer
  // to it is worse than no answer, because it looks current.
  app.addHook("onSend", async (_request, reply) => {
    reply.header("Cache-Control", "no-store");
  });
}

/** The shared stylesheet and each page's script and stylesheet, built once at start-up. */
async function serveAssets(app: FastifyInstance, pages: readonly Page<unknown>[]): Promise<void> {
  const assets = new Map<string, { type: string; body: string }>();
  assets.set("styles.css", { type: "text/css", body: await readFile(join(ROOT, "web", "styles.css"), "utf8") });
  for (const page of pages) {
    assets.set(`${page.name}.js`, { type: "text/javascript", body: await bundle(page) });
    if (page.stylesheet) assets.set(`${page.name}.css`, { type: "text/css", body: await readFile(page.stylesheet, "utf8") });
  }
  app.get<{ Params: { file: string } }>("/assets/:file", async (request, reply) => {
    const asset = assets.get(request.params.file);
    if (!asset) return reply.code(404).send("not found");
    return reply.type(asset.type).send(asset.body);
  });
}

/** Each page's HTML, event stream and own routes; `/` redirects to the first. */
function routePages(app: FastifyInstance, pages: readonly Page<unknown>[]): void {
  const [home] = pages;
  if (home) app.get("/", async (_request, reply) => reply.redirect(home.path));
  for (const page of pages) {
    for (const path of [page.path, `${page.path}/`]) {
      app.get(path, async (_request, reply) => reply.type("text/html; charset=utf-8").send(shell(page, pages)));
    }
    app.get(`/events/${page.name}`, (request, reply) => streamSnapshots(page, request, reply));
    page.routes?.(app);
  }
}

/**
 * What the watchdog probes. HTTP rather than a bare TCP connect, so a wedged event loop -- which
 * still accepts connections at the kernel -- reads as down.
 */
function serveHealth(app: FastifyInstance, pages: readonly Page<unknown>[]): void {
  app.get("/healthz", async () => ({
    ok: true,
    draining: isDraining(),
    running: runningWork(),
    pages: Object.fromEntries(pages.map((page) => {
      const { version, checkedAt } = page.store.get();
      return [page.name, { version, checkedAt }];
    })),
  }));
}

/** Watches the checkout for merged changes and restarts onto them (see autodeploy.ts). */
function watchForMerges(restart: (reason: string) => void): Autodeploy {
  return new Autodeploy({
    root: ROOT,
    restart,
    run: runCommand,
    watchFn: watchTree,
    readLock: () => readTextOrEmpty(join(ROOT, "package-lock.json")),
  });
}

async function main(): Promise<void> {
  const listenPort = port(systemEnvironment());
  const pages = createPages();
  const app = Fastify({ logger: { level: "warn" }, forceCloseConnections: true });
  guardRequests(app, listenPort);
  await serveAssets(app, pages);
  routePages(app, pages);
  serveHealth(app, pages);

  let stopping = false;
  let autodeploy: Autodeploy | null = null;
  const shutdown = async (signal: string) => {
    if (stopping) return;
    stopping = true;
    autodeploy?.stop();
    const busy = runningWork();
    if (busy.length) console.log(`${signal}: draining ${busy.map((work) => work.label).join(", ")} before exit`);
    await drain();
    pages.forEach((page) => page.stop());
    // What is left running is background reading (a roster eval, an ssh probe) nothing waits on:
    // ended here, or each restart leaves one behind beside the next process's own.
    // The fleet page's commands run through fleetkit's executor, the rest through this one.
    const killed = killRunningCommands() + killFleetCommands();
    if (killed) console.log(`${signal}: killed ${killed} background command(s) still running`);
    await app.close();
    process.exit(0);
  };
  watchOwnBinary({
    executable: systemExecutable(),
    exists: systemFileExists,
    every: systemEvery,
    onGone: () => void shutdown("node binary replaced"),
    log: console.log,
  });
  process.on("SIGTERM", () => void shutdown("SIGTERM"));
  process.on("SIGINT", () => void shutdown("SIGINT"));

  // Bind before any source starts: the watchdog restarts a process whose port does not answer,
  // and a slow start-up that looked dead would be killed mid-build into a crash loop.
  await app.listen({ port: listenPort, host: HOST });
  for (const page of pages) console.log(`kinowo ${page.title} on http://${HOST}:${listenPort}${page.path}`);
  for (const page of pages) await page.start();
  if (autodeployOn(systemEnvironment())) {
    autodeploy = watchForMerges((reason) => void shutdown(reason));
    autodeploy.start();
    console.log(`autodeploy: watching ${ROOT} for merged changes`);
  }
}

main().catch((error: unknown) => {
  console.error(error);
  process.exit(1);
});
