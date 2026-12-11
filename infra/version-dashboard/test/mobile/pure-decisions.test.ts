import { describe, expect, it } from "vitest";
import { playPayload } from "../../src/app-stores/clients.js";
import { mobileTagName, tagFetchFailure } from "../../src/mobile/git.js";

const result = (over: { code: number | null; stderr?: string; timedOut?: boolean }) => ({ stdout: "", stderr: "", timedOut: false, ...over });

describe("tagFetchFailure", () => {
  it("is null when the fetch worked", () => expect(tagFetchFailure(result({ code: 0, stderr: "noise" }))).toBeNull());
  it("says timed out before anything else", () => expect(tagFetchFailure(result({ code: null, stderr: "x", timedOut: true }))).toBe("timed out"));
  it("prefers git's stderr", () => expect(tagFetchFailure(result({ code: 128, stderr: " fatal: no remote \n" }))).toBe("fatal: no remote"));
  it("falls back to the exit code", () => expect(tagFetchFailure(result({ code: 1 }))).toBe("exit 1"));
});

describe("mobileTagName", () => {
  it("joins platform and version", () => expect(mobileTagName("ios", "2.0.9")).toBe("mobile-ios-2.0.9"));
  it("is null without a platform or a version", () => {
    expect(mobileTagName("", "2.0.9")).toBeNull();
    expect(mobileTagName("ios", null)).toBeNull();
  });
});

describe("playPayload", () => {
  it("keeps a given body", () => expect(playPayload("PUT", "{}")).toBe("{}"));
  it("sends an empty body for a bodiless POST", () => expect(playPayload("POST", undefined)).toBe(""));
  it("sends none for other bodiless methods", () => expect(playPayload("GET", undefined)).toBeUndefined());
});
