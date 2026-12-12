import { describe, expect, it } from "vitest";
import { checkedHttp } from "../src/shared/http.js";
import { HttpError } from "../src/values/failures.js";

// The checked client used to hand back any status for the caller to interpret -- the shape that let a
// failed read be read as "no data". A non-2xx now throws unless the caller names it.
describe("checkedHttp", () => {
  const answering = (status: number, body = "") => checkedHttp(async () => ({ status, headers: new Headers(), body }));

  it("returns a 2xx answer", async () => {
    expect((await answering(204)("https://x/", { timeoutMs: 1 })).status).toBe(204);
  });

  it("throws an HttpError on a non-2xx the caller did not accept", async () => {
    await expect(answering(503, "<html>Service Unavailable</html>")("https://x/", { timeoutMs: 1 })).rejects.toBeInstanceOf(HttpError);
    await expect(answering(404)("https://x/", { timeoutMs: 1 })).rejects.toThrow("HTTP 404 from https://x/");
  });

  it("returns a non-2xx the caller listed as an answer", async () => {
    const response = await answering(404, "none")("https://x/", { timeoutMs: 1, acceptStatuses: [404] });
    expect(response.status).toBe(404);
    await expect(answering(500)("https://x/", { timeoutMs: 1, acceptStatuses: [404] })).rejects.toBeInstanceOf(HttpError);
  });
});
