import { findConflicts, isPuzzleLine, isValidHint, isValidSolution } from "./puzzle";

export class ApiError extends Error {
  constructor(message: string, public readonly code: string, public readonly status?: number) {
    super(message);
    this.name = "ApiError";
  }
}

function isObject(value: unknown): value is Record<string, unknown> {
  return typeof value === "object" && value !== null && !Array.isArray(value);
}

function unexpectedResponse(): ApiError {
  return new ApiError("The solver returned an unexpected response. Try again.", "unexpected_response");
}

function httpError(status: number, body: unknown): ApiError {
  if (status === 429) {
    return new ApiError("Too many requests. Wait a moment and try again.", "rate_limited", status);
  }

  const error = isObject(body) ? body.error : undefined;
  if (isObject(error) && typeof error.code === "string" && typeof error.message === "string" && error.message.trim()) {
    return new ApiError(error.message, error.code, status);
  }

  return new ApiError(`The solver API returned HTTP ${status}. Try again.`, "http_error", status);
}

export function createApi(baseUrl: string, fetcher: typeof fetch = fetch) {
  const base = baseUrl.replace(/\/+$/, "");

  async function request(path: string, init: RequestInit): Promise<unknown> {
    let response: Response;
    try {
      response = await fetcher(`${base}${path}`, init);
    } catch (error) {
      if (init.signal?.aborted) throw error;
      throw new ApiError("Could not reach the solver API. Check the connection and try again.", "network_error");
    }

    let body: unknown;
    try {
      body = await response.json();
    } catch (error) {
      if (init.signal?.aborted) throw error;
      if (response.ok) throw unexpectedResponse();
    }

    if (!response.ok) throw httpError(response.status, body);
    return body;
  }

  return {
    async generate(signal?: AbortSignal): Promise<string> {
      const body = await request("/generate", { method: "GET", cache: "no-store", signal });
      const puzzle = isObject(body) ? body.puzzle : undefined;
      if (!isPuzzleLine(puzzle) || findConflicts(puzzle).size > 0) throw unexpectedResponse();
      return puzzle;
    },

    async solve(puzzle: string, signal?: AbortSignal): Promise<string> {
      const body = await request("/solve", {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({ puzzle }),
        signal,
      });
      const solution = isObject(body) ? body.solution : undefined;
      if (!isValidSolution(puzzle, solution)) throw unexpectedResponse();
      return solution;
    },

    async hint(puzzle: string, signal?: AbortSignal): Promise<string> {
      const body = await request("/hint", {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({ puzzle }),
        signal,
      });
      const hinted = isObject(body) ? body.puzzle : undefined;
      if (!isValidHint(puzzle, hinted)) throw unexpectedResponse();
      return hinted;
    },
  };
}
