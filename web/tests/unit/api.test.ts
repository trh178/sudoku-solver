import { describe, expect, it, vi } from "vitest";
import { ApiError, createApi } from "../../src/api";

const puzzle = "000260701680070090190004500820100040004602900050003028009300074040050036703018000";
const solution = "435269781682571493197834562826195347374682915951743628519326874248957136763418259";
const hint = `4${puzzle.slice(1)}`;

function json(body: unknown, status = 200): Response {
  return new Response(JSON.stringify(body), { status, headers: { "Content-Type": "application/json" } });
}

describe("Sudoku API client", () => {
  it("generates a fresh puzzle from a configurable base URL", async () => {
    const fetcher = vi.fn<typeof fetch>().mockResolvedValue(json({ puzzle }));
    const api = createApi("https://example.test/", fetcher);
    expect(await api.generate()).toBe(puzzle);
    expect(fetcher).toHaveBeenCalledWith("https://example.test/generate", expect.objectContaining({ method: "GET", cache: "no-store" }));
  });

  it("posts the exact canonical puzzle and passes the cancellation signal", async () => {
    const fetcher = vi.fn<typeof fetch>().mockResolvedValue(json({ solution }));
    const controller = new AbortController();
    const api = createApi("/api", fetcher);

    expect(await api.solve(puzzle, controller.signal)).toBe(solution);
    expect(fetcher).toHaveBeenCalledWith("/api/solve", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ puzzle }),
      signal: controller.signal,
    });
  });

  it("posts the current puzzle to hint and returns one updated digit", async () => {
    const fetcher = vi.fn<typeof fetch>().mockResolvedValue(json({ puzzle: hint }));
    const controller = new AbortController();
    const api = createApi("https://example.test/", fetcher);

    expect(await api.hint(puzzle, controller.signal)).toBe(hint);
    expect(fetcher).toHaveBeenCalledWith("https://example.test/hint", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ puzzle }),
      signal: controller.signal,
    });
  });

  it.each([{}, { puzzle }, { puzzle: solution }, { puzzle: `6${puzzle.slice(1)}` }])(
    "rejects a hint response that does not preserve a valid single placement", async (body) => {
      const fetcher = vi.fn<typeof fetch>().mockResolvedValue(json(body));
      await expect(createApi("/api", fetcher).hint(puzzle)).rejects.toMatchObject({ code: "unexpected_response" });
    },
  );

  it.each([
    ["no_hint_available", "No deductive hint is available with the current solving rules."],
    ["puzzle_already_solved", "The puzzle is already solved."],
  ])("preserves a structured hint error", async (code, message) => {
    const fetcher = vi.fn<typeof fetch>().mockResolvedValue(json({ error: { code, message } }, 422));
    await expect(createApi("/api", fetcher).hint(puzzle)).rejects.toMatchObject({ status: 422, code, message });
  });

  it.each([{}, null, { puzzle: "12" }, { puzzle: "9".repeat(81) }])("rejects an invalid generated puzzle", async (body) => {
    const fetcher = vi.fn<typeof fetch>().mockResolvedValue(json(body));
    await expect(createApi("/api", fetcher).generate()).rejects.toMatchObject({ code: "unexpected_response" });
  });

  it.each([{}, { solution: puzzle }, { solution: "1".repeat(81) }, { solution: "0".repeat(81) }])(
    "rejects an invalid solved board", async (body) => {
      const fetcher = vi.fn<typeof fetch>().mockResolvedValue(json(body));
      await expect(createApi("/api", fetcher).solve(puzzle)).rejects.toMatchObject({ code: "unexpected_response" });
    },
  );

  it("rejects a valid completed board that contradicts the submitted clues", async () => {
    const fetcher = vi.fn<typeof fetch>().mockResolvedValue(json({ solution }));
    await expect(createApi("/api", fetcher).solve(`2${puzzle.slice(1)}`)).rejects.toMatchObject({ code: "unexpected_response" });
  });

  it.each([
    [400, "invalid_puzzle", "Duplicate clue 3 in Row 1."],
    [422, "no_solution", "The puzzle has no solution."],
    [503, "work_limit_exceeded", "The solver reached its work limit."],
  ] as const)("preserves structured HTTP %s error messages", async (status, code, message) => {
    const fetcher = vi.fn<typeof fetch>().mockResolvedValue(json({ error: { code, message } }, status));
    await expect(createApi("/api", fetcher).solve(puzzle)).rejects.toMatchObject({ status, code, message });
  });

  it("explains rate limits and unexpected gateway failures", async () => {
    const fetcher = vi.fn<typeof fetch>()
      .mockResolvedValueOnce(new Response("Too many requests", { status: 429 }))
      .mockResolvedValueOnce(new Response("Bad gateway", { status: 502 }));
    const api = createApi("/api", fetcher);

    await expect(api.generate()).rejects.toMatchObject({ code: "rate_limited", status: 429 });
    await expect(api.generate()).rejects.toMatchObject({ code: "http_error", status: 502 });
  });

  it("rejects a successful HTTP response without valid JSON", async () => {
    const fetcher = vi.fn<typeof fetch>().mockResolvedValue(new Response("not JSON"));
    await expect(createApi("/api", fetcher).generate()).rejects.toMatchObject({ code: "unexpected_response" });
  });

  it("returns a readable message for network errors", async () => {
    const fetcher = vi.fn<typeof fetch>().mockRejectedValue(new TypeError("Failed to fetch"));
    const result = createApi("/api", fetcher).generate();
    await expect(result).rejects.toBeInstanceOf(ApiError);
    await expect(result).rejects.toMatchObject({ code: "network_error" });
  });

  it("does not convert a canceled request into a network error", async () => {
    const controller = new AbortController();
    const abortError = new DOMException("Aborted", "AbortError");
    const fetcher = vi.fn<typeof fetch>().mockRejectedValue(abortError);
    controller.abort();
    await expect(createApi("/api", fetcher).generate(controller.signal)).rejects.toBe(abortError);
  });
});
