import { HttpError } from "../values/failures.js";

export interface HttpResponse {
  readonly status: number;
  readonly headers: Headers;
  readonly body: string;
}

export interface HttpRequest {
  /** GET when omitted. */
  readonly method?: string;
  readonly headers?: Record<string, string>;
  readonly body?: string;
  readonly timeoutMs: number;
  /** Non-2xx statuses this caller reads as an answer (a 404 meaning "none here"). Every other
   * non-2xx throws an HttpError: a status nobody named is a failed read, never data. */
  readonly acceptStatuses?: readonly number[];
}

export type HttpClient = (url: string, init: HttpRequest) => Promise<HttpResponse>;

export const fetchClient: HttpClient = async (url, init) => {
  const response = await fetch(url, {
    method: init.method ?? "GET",
    headers: init.headers,
    body: init.body,
    signal: AbortSignal.timeout(init.timeoutMs),
  });
  return { status: response.status, headers: response.headers, body: await response.text() };
};

/** Every outbound HTTP request goes through the client this returns, built once at the composition
 * root over `client`. It throws on a network failure, and an HttpError on any non-2xx the caller did
 * not list in `acceptStatuses` -- the raw client handed every status back for the caller to
 * interpret, which is how a failed read gets interpreted as "no data". */
export function checkedHttp(client: HttpClient = fetchClient): HttpClient {
  return async (url, init) => {
    const response = await client(url, init);
    const ok = response.status >= 200 && response.status < 300;
    if (!ok && !(init.acceptStatuses ?? []).includes(response.status)) throw new HttpError(url, response.status, response.body);
    return response;
  };
}
