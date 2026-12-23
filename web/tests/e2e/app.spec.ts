import { expect, test } from "@playwright/test";
import type { Locator, Page } from "@playwright/test";
import { readFileSync } from "node:fs";
import { EMPTY_PUZZLE, isValidSolution } from "../../src/puzzle";

const sample = "000260701680070090190004500820100040004602900050003028009300074040050036703018000";
const sampleSolution = "435269781682571493197834562826195347374682915951743628519326874248957136763418259";
const pool = new Set(
  readFileSync(new URL("../../../puzzles/puzzle-pool", import.meta.url), "utf8")
    .split(/\r?\n/).map((line) => line.trim()).filter(Boolean),
);

function cell(page: Page, index: number) {
  return page.getByRole("gridcell").nth(index);
}

function displayedLine(page: Page): Promise<string> {
  return page.getByRole("gridcell").evaluateAll((elements) =>
    elements.map((element) => element.getAttribute("data-digit")).join(""),
  );
}

async function paste(page: Page, line: string): Promise<void> {
  if (await page.locator("#paste-panel").getAttribute("open") === null) {
    await page.getByText("Paste puzzle", { exact: true }).click();
  }
  await page.getByLabel("81-digit puzzle").fill(line);
  await page.getByRole("button", { name: "Load puzzle" }).click();
}

test.beforeEach(async ({ page }) => {
  await page.goto("/");
  await expect(page.getByRole("gridcell")).toHaveCount(81);
});

test("touch or mouse entry highlights and corrects conflicting clues", async ({ page, hasTouch }) => {
  const press = (target: Locator) => hasTouch ? target.tap() : target.click();
  const hintButton = page.getByRole("button", { name: "Get hint" });
  await expect(hintButton).toBeDisabled();
  await press(cell(page, 0));
  await press(page.getByRole("button", { name: "5", exact: true }));
  await expect(cell(page, 0)).toHaveAttribute("data-digit", "5");
  await expect(page.locator("#clue-count")).toHaveText("1 clue");

  await press(cell(page, 8));
  await press(page.getByRole("button", { name: "5", exact: true }));
  await expect(cell(page, 0)).toHaveAttribute("aria-invalid", "true");
  await expect(cell(page, 8)).toHaveAttribute("aria-invalid", "true");
  await expect(page.getByRole("status")).toContainText("duplicate clues");
  await expect(page.getByRole("button", { name: "Solve puzzle" })).toBeDisabled();
  await expect(hintButton).toBeDisabled();

  await press(page.getByRole("button", { name: "Erase selected cell" }));
  await expect(cell(page, 8)).toHaveAttribute("data-digit", "0");
  await expect(cell(page, 0)).toHaveAttribute("aria-invalid", "false");
  await expect(page.getByRole("button", { name: "Solve puzzle" })).toBeEnabled();
  await expect(hintButton).toBeEnabled();
});

test("keyboard entry and arrow keys preserve the selected cell", async ({ page }) => {
  await cell(page, 0).focus();
  await page.keyboard.press("8");
  await expect(cell(page, 0)).toHaveAttribute("data-digit", "8");
  await page.keyboard.press("ArrowRight");
  await expect(cell(page, 1)).toHaveAttribute("aria-selected", "true");
  await page.keyboard.press("ArrowDown");
  await expect(cell(page, 10)).toHaveAttribute("aria-selected", "true");
  await page.keyboard.press("9");
  await expect(cell(page, 10)).toHaveAttribute("data-digit", "9");
  await page.keyboard.press("Backspace");
  await expect(cell(page, 10)).toHaveAttribute("data-digit", "0");
  await page.keyboard.press("End");
  await expect(cell(page, 17)).toHaveAttribute("aria-selected", "true");
  await page.keyboard.press("ArrowRight");
  await expect(cell(page, 17)).toHaveAttribute("aria-selected", "true");
});

test("pasted original puzzle solves through the real API and keeps original clues editable", async ({ page }) => {
  const formatted = Array.from({ length: 9 }, (_, row) => sample.slice(row * 9, row * 9 + 9)).join("\n");
  await paste(page, formatted);
  await expect.poll(() => displayedLine(page)).toBe(sample);
  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await expect(page.getByRole("heading", { name: "Solution", exact: true })).toBeVisible();
  await expect.poll(() => displayedLine(page)).toBe(sampleSolution);
  await expect(cell(page, 3)).toHaveAttribute("data-kind", "clue");
  await expect(cell(page, 0)).toHaveAttribute("data-kind", "solution");
  await expect(page.getByRole("button", { name: "Copy solution" })).toBeEnabled();

  await page.getByRole("button", { name: "Edit puzzle" }).click();
  await expect.poll(() => displayedLine(page)).toBe(sample);
  await expect(page.getByRole("button", { name: "Copy solution" })).toBeDisabled();
  await cell(page, 0).click();
  await page.getByRole("button", { name: "4", exact: true }).click();
  await expect.poll(() => displayedLine(page)).toBe(`4${sample.slice(1)}`);

  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await expect.poll(() => displayedLine(page)).toBe(sampleSolution);
  await cell(page, 0).click();
  await page.getByRole("button", { name: "Erase selected cell" }).click();
  await expect.poll(() => displayedLine(page)).toBe(sample);
  await expect(page.getByRole("heading", { name: "Enter puzzle" })).toBeVisible();
});

test("successive hints through the real API fill one cell at a time and preserve progress", async ({ page }) => {
  await page.addInitScript(() => {
    Object.defineProperty(navigator, "clipboard", {
      configurable: true,
      value: { writeText: async (text: string) => { sessionStorage.setItem("test-copy", text); } },
    });
  });
  await page.reload();
  await paste(page, sample);
  const button = page.getByRole("button", { name: "Get hint" });
  const firstRequest = page.waitForRequest("**/api/hint");
  await button.click();
  expect((await firstRequest).postDataJSON()).toEqual({ puzzle: sample });
  const first = `4${sample.slice(1)}`;
  await expect.poll(() => displayedLine(page)).toBe(first);
  await expect(cell(page, 0)).toHaveAttribute("aria-selected", "true");
  await expect(cell(page, 0)).toHaveAttribute("data-kind", "clue");
  await expect(page.getByRole("status")).toHaveText("Hint: row 1, column 1 is 4.");
  await expect(page.locator("#clue-count")).toHaveText(`${[...first].filter((digit) => digit !== "0").length} clues`);
  await expect(page.getByRole("button", { name: "Copy solution" })).toBeDisabled();

  const secondRequest = page.waitForRequest("**/api/hint");
  await button.click();
  expect((await secondRequest).postDataJSON()).toEqual({ puzzle: first });
  const second = `43${sample.slice(2)}`;
  await expect.poll(() => displayedLine(page)).toBe(second);
  await expect(cell(page, 1)).toHaveAttribute("aria-selected", "true");
  await expect(page.getByRole("status")).toHaveText("Hint: row 1, column 2 is 3.");

  await page.getByRole("button", { name: "Copy input", exact: true }).click();
  await expect(page.getByRole("status")).toHaveText("Input copied.");
  expect(await page.evaluate(() => sessionStorage.getItem("test-copy"))).toBe(second);

  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await expect.poll(() => displayedLine(page)).toBe(sampleSolution);
  await expect(button).toBeDisabled();
  await page.getByRole("button", { name: "Edit puzzle" }).click();
  await expect.poll(() => displayedLine(page)).toBe(second);
  await cell(page, 1).click();
  await page.getByRole("button", { name: "Erase selected cell" }).click();
  await expect.poll(() => displayedLine(page)).toBe(first);
  await expect(button).toBeEnabled();
});

test("the final hint completes the board and disables further hints", async ({ page }) => {
  const incomplete = `${sampleSolution.slice(0, 80)}0`;
  await paste(page, incomplete);
  const button = page.getByRole("button", { name: "Get hint" });
  await button.click();
  await expect.poll(() => displayedLine(page)).toBe(sampleSolution);
  await expect(page.getByRole("status")).toHaveText("Hint: row 9, column 9 is 9. Puzzle complete!");
  await expect(button).toBeDisabled();
  await expect(cell(page, 80)).toHaveAttribute("aria-selected", "true");
  await page.getByRole("button", { name: "Erase selected cell" }).click();
  await expect.poll(() => displayedLine(page)).toBe(incomplete);
  await expect(button).toBeEnabled();
});

test("a puzzle without a supported deduction stays intact and can still be solved", async ({ page }) => {
  const noHintPuzzle = readFileSync(new URL("../../../puzzles/sample-puzzles/puzzle5", import.meta.url), "utf8").replace(/\s/g, "");
  await paste(page, noHintPuzzle);
  const button = page.getByRole("button", { name: "Get hint" });
  await button.click();
  await expect(page.getByRole("status")).toHaveText("No deductive hint is available with the current solving rules.");
  expect(await displayedLine(page)).toBe(noHintPuzzle);
  await expect(button).toBeEnabled();
  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await expect(page.getByRole("heading", { name: "Solution", exact: true })).toBeVisible();
  expect(isValidSolution(noHintPuzzle, await displayedLine(page))).toBe(true);
});

test("malformed hint responses and network failures preserve the puzzle and allow retry", async ({ page }) => {
  await paste(page, sample);
  const button = page.getByRole("button", { name: "Get hint" });
  await page.route("**/api/hint", (route) => route.fulfill({ json: { puzzle: sampleSolution } }));
  await button.click();
  await expect(page.getByRole("status")).toContainText("unexpected response");
  expect(await displayedLine(page)).toBe(sample);
  await page.unroute("**/api/hint");

  await page.route("**/api/hint", (route) => route.abort());
  await button.click();
  await expect(page.getByRole("status")).toContainText("Could not reach the solver API");
  expect(await displayedLine(page)).toBe(sample);
  await page.unroute("**/api/hint");

  await button.click();
  await expect.poll(() => displayedLine(page)).toBe(`4${sample.slice(1)}`);
});

test("editing while a hint is pending cancels it and keeps the new entry", async ({ page }) => {
  await paste(page, sample);
  let release!: () => void;
  let completed!: () => void;
  const gate = new Promise<void>((resolve) => { release = resolve; });
  const done = new Promise<void>((resolve) => { completed = resolve; });
  await page.route("**/api/hint", async (route) => {
    await gate;
    try {
      await route.fulfill({ json: { puzzle: `4${sample.slice(1)}` } });
    } catch {
      // The request is aborted when the player edits the puzzle.
    } finally {
      completed();
    }
  });

  const started = page.waitForRequest("**/api/hint");
  await page.getByRole("button", { name: "Get hint" }).click();
  await started;
  await expect(page.getByRole("button", { name: "Finding hint…" })).toBeDisabled();
  await expect(page.getByRole("button", { name: "Solve puzzle" })).toBeDisabled();
  await expect(page.getByRole("button", { name: "Copy input" })).toBeDisabled();
  await cell(page, 1).click();
  await page.getByRole("button", { name: "3", exact: true }).click();
  release();
  await done;
  await expect.poll(() => displayedLine(page)).toBe(`03${sample.slice(2)}`);
  await expect(page.getByRole("status")).toHaveText("Tap a cell, then choose a digit.");
  await expect(page.getByRole("button", { name: "Get hint" })).toBeEnabled();
});

test("random puzzle comes from the bundled API pool and can be solved", async ({ page }) => {
  await page.getByRole("button", { name: "Random puzzle" }).click();
  await expect(page.getByRole("status")).toContainText("Random puzzle loaded");
  const generated = await displayedLine(page);
  expect(pool.has(generated)).toBe(true);

  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await expect(page.getByRole("heading", { name: "Solution", exact: true })).toBeVisible();
  expect(isValidSolution(generated, await displayedLine(page))).toBe(true);
});

test("invalid paste never replaces the current puzzle, and clear resets the board", async ({ page }) => {
  await paste(page, sample);
  await paste(page, "123");
  await expect(page.getByRole("alert")).toHaveText("Enter exactly 81 digits from 0 to 9.");
  expect(await displayedLine(page)).toBe(sample);
  await page.getByRole("button", { name: "Clear board" }).click();
  await expect.poll(() => displayedLine(page)).toBe(EMPTY_PUZZLE);
  await expect(page.locator("#clue-count")).toHaveText("0 clues");
  await expect(page.getByRole("alert")).toBeHidden();
});

test("copies the input clues and solution as separate canonical lines", async ({ page }) => {
  await page.addInitScript(() => {
    Object.defineProperty(navigator, "clipboard", {
      configurable: true,
      value: { writeText: async (text: string) => { sessionStorage.setItem("test-copy", text); } },
    });
  });
  await page.reload();
  await paste(page, sample);
  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await expect(page.getByRole("heading", { name: "Solution", exact: true })).toBeVisible();

  await page.getByRole("button", { name: "Copy input", exact: true }).click();
  await expect(page.getByRole("status")).toHaveText("Input copied.");
  expect(await page.evaluate(() => sessionStorage.getItem("test-copy"))).toBe(sample);

  await page.getByRole("button", { name: "Copy solution", exact: true }).click();
  await expect(page.getByRole("status")).toHaveText("Solution copied.");
  expect(await page.evaluate(() => sessionStorage.getItem("test-copy"))).toBe(sampleSolution);
});

test("clipboard denial offers a selectable puzzle line", async ({ page }) => {
  await page.addInitScript(() => {
    Object.defineProperty(navigator, "clipboard", {
      configurable: true,
      value: { writeText: async () => { throw new DOMException("Denied", "NotAllowedError"); } },
    });
  });
  await page.reload();
  await paste(page, sample);
  await page.getByRole("button", { name: "Copy input", exact: true }).click();
  await expect(page.getByLabel("Select and copy the puzzle line")).toHaveValue(sample);
  await expect(page.getByRole("status")).toContainText("Clipboard unavailable");
});

test("API errors preserve the puzzle and permit retry", async ({ page }) => {
  await paste(page, sample);
  await page.route("**/api/solve", (route) => route.fulfill({
    status: 422,
    json: { error: { code: "no_solution", message: "The puzzle has no solution." } },
  }));
  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await expect(page.getByRole("status")).toHaveText("The puzzle has no solution.");
  expect(await displayedLine(page)).toBe(sample);
  await expect(page.getByRole("button", { name: "Solve puzzle" })).toBeEnabled();

  await page.unroute("**/api/solve");
  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await expect.poll(() => displayedLine(page)).toBe(sampleSolution);
});

test("network failure leaves the entered clues intact", async ({ page }) => {
  await paste(page, sample);
  await page.route("**/api/generate", (route) => route.abort());
  await page.getByRole("button", { name: "Random puzzle" }).click();
  await expect(page.getByRole("status")).toContainText("Could not reach the solver API");
  expect(await displayedLine(page)).toBe(sample);
  await expect(page.getByRole("button", { name: "Random puzzle" })).toBeEnabled();
});

test("editing while a solve is pending prevents stale solutions", async ({ page }) => {
  await paste(page, sample);
  let release!: () => void;
  let completed!: () => void;
  const gate = new Promise<void>((resolve) => { release = resolve; });
  const done = new Promise<void>((resolve) => { completed = resolve; });
  await page.route("**/api/solve", async (route) => {
    await gate;
    try {
      await route.fulfill({ status: 200, json: { solution: sampleSolution } });
    } catch {
      // The client cancels this request when the underlying puzzle changes.
    } finally {
      completed();
    }
  });

  const requestStarted = page.waitForRequest("**/api/solve");
  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await requestStarted;
  await expect(page.getByRole("button", { name: "Solving…" })).toBeDisabled();
  await page.getByRole("button", { name: "Clear board" }).click();
  release();
  await done;
  await expect.poll(() => displayedLine(page)).toBe(EMPTY_PUZZLE);
  await expect(page.getByRole("heading", { name: "Enter puzzle" })).toBeVisible();
});

test("manual input interrupts a pending random puzzle", async ({ page }) => {
  let release!: () => void;
  let completed!: () => void;
  const gate = new Promise<void>((resolve) => { release = resolve; });
  const done = new Promise<void>((resolve) => { completed = resolve; });
  await page.route("**/api/generate", async (route) => {
    await gate;
    try {
      await route.fulfill({ status: 200, json: { puzzle: sample } });
    } catch {
      // The request may already be aborted by manual entry.
    } finally {
      completed();
    }
  });

  const requestStarted = page.waitForRequest("**/api/generate");
  await page.getByRole("button", { name: "Random puzzle" }).click();
  await requestStarted;
  await cell(page, 0).click();
  await page.getByRole("button", { name: "5", exact: true }).click();
  release();
  await done;
  await expect.poll(() => displayedLine(page)).toBe(`5${"0".repeat(80)}`);
  await expect(page.getByRole("button", { name: "Random puzzle" })).toBeEnabled();
});

test("grid and controls fit the viewport and support a narrow phone", async ({ page }, testInfo) => {
  const grid = page.getByRole("grid");
  const bounds = await grid.boundingBox();
  expect(bounds).not.toBeNull();
  expect(Math.abs(bounds!.width - bounds!.height)).toBeLessThan(2);
  expect(await page.evaluate(() => document.documentElement.scrollWidth <= window.innerWidth)).toBe(true);

  await paste(page, sample);
  await page.screenshot({ path: testInfo.outputPath("manual-entry.png"), fullPage: true });
  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await expect.poll(() => displayedLine(page)).toBe(sampleSolution);
  await page.screenshot({ path: testInfo.outputPath("solved.png"), fullPage: true });

  await page.setViewportSize({ width: 320, height: 700 });
  expect(await page.evaluate(() => document.documentElement.scrollWidth <= window.innerWidth)).toBe(true);
  await expect(page.getByRole("button", { name: "Get hint" })).toBeVisible();
  await expect(page.getByRole("button", { name: "Copy solution" })).toBeVisible();
});
