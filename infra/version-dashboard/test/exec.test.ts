import { describe, expect, it } from "vitest";
import { createCommandRunner, keepTail, STREAMED_OUTPUT_CAP } from "../src/shared/exec.js";

describe("a command that runs past its timeout", () => {
  it("is killed with everything it started, so a grandchild holding the pipes cannot hang the result", async () => {
    // `sh` starts a `sleep` that inherits stdout. Killing only `sh` left the sleep holding the pipe
    // open, `close` never fired, and the promise -- a job's `done`, a machine's slot -- never resolved.
    const result = await Promise.race([
      createCommandRunner().run(["sh", "-c", "sleep 30; echo never"], { timeoutMs: 200 }),
      new Promise<"hung">((resolve) => setTimeout(() => resolve("hung"), 5_000)),
    ]);
    expect(result).not.toBe("hung");
    expect(result).toMatchObject({ timedOut: true, code: null });
  });
});

describe("a command still running when the process shuts down", () => {
  it("is killed with everything it started, so no restart leaves it behind", async () => {
    const commands = createCommandRunner();
    let markStarted = () => {};
    const started = new Promise<void>((resolve) => (markStarted = resolve));
    const run = commands.run(["sh", "-c", "sleep 30 & echo started; wait; echo never"], { timeoutMs: 60_000, onLine: (line) => line === "started" && markStarted() });
    await started; // the sleep is forked BEFORE the line: a group kill racing the shell's fork lets it survive
    expect(commands.killRunning()).toBe(1);
    const result = await Promise.race([run, new Promise<"hung">((resolve) => setTimeout(() => resolve("hung"), 5_000))]);
    expect(result).toMatchObject({ code: null, timedOut: false });
    expect(commands.killRunning()).toBe(0);
  });
});

describe("two command runners", () => {
  it("each end only the commands they started: the running set is the runner's, not the module's", async () => {
    const mine = createCommandRunner();
    const other = createCommandRunner();
    let markStarted = () => {};
    const started = new Promise<void>((resolve) => (markStarted = resolve));
    const run = other.run(["sh", "-c", "sleep 30 & echo started; wait; echo never"], { timeoutMs: 60_000, onLine: (line) => line === "started" && markStarted() });
    await started; // the sleep is forked BEFORE the line: a group kill racing the shell's fork let the sleep survive and hold the pipe until the 15 s test timeout
    expect(mine.killRunning()).toBe(0);
    expect(other.killRunning()).toBe(1);
    expect(await run).toMatchObject({ timedOut: false, code: null });
  });
});

describe("a streamed command's output", () => {
  it("keeps only its tail in the result, behind a marker saying how much went", async () => {
    const lines: string[] = [];
    const result = await createCommandRunner().run(["sh", "-c", `i=0; while [ $i -lt 20000 ]; do echo line-$i; i=$((i+1)); done`],
      { timeoutMs: 30_000, onLine: (line) => lines.push(line) });
    expect(lines).toHaveLength(20_000);
    expect(result.stdout.length).toBeLessThan(STREAMED_OUTPUT_CAP + 100);
    expect(result.stdout).toMatch(/^\[… \d+ characters truncated …\]\n/);
    expect(result.stdout.trimEnd().endsWith("line-19999")).toBe(true);
  });

  it("counts every truncation into one marker", () => {
    let kept = "";
    for (let i = 0; i < 10; i++) kept = keepTail(kept, "x".repeat(10), 25);
    expect(kept).toBe(`[… 75 characters truncated …]\n${"x".repeat(25)}`);
  });

  it("is kept whole when it is not streamed", async () => {
    const result = await createCommandRunner().run(["sh", "-c", `head -c 100000 /dev/zero | tr '\\0' a`], { timeoutMs: 30_000 });
    expect(result.stdout).toHaveLength(100_000);
  });
});
