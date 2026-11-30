// What a failure says, as values apart from the adapters that raise them: the error a non-2xx answer becomes, and the
// line a failed command is reported as.

/** The server answered, with a status that is not 2xx and that the caller did not accept. */
export class HttpError extends Error {
  constructor(readonly url: string, readonly status: number, body: string) {
    super(`HTTP ${status} from ${url}${body.trim() ? `: ${body.trim().slice(0, 300)}` : ""}`);
    this.name = "HttpError";
  }
}

/** What a finished command left: structurally a `CommandResult`. */
export interface FailedCommand {
  readonly code: number | null;
  readonly stdout: string;
  readonly stderr: string;
  readonly timedOut: boolean;
}

/** One line for a command that timed out or exited non-zero: its last three lines of output. */
export function describeFailure(argv: readonly string[], result: FailedCommand): string {
  if (result.timedOut) return `${argv[0]} timed out`;
  const message = (result.stderr || result.stdout).trim().split("\n").slice(-3).join(" ");
  return `${argv[0]} exited ${result.code ?? "abnormally"}${message ? `: ${message}` : ""}`;
}
