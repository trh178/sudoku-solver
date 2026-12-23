import { describe, expect, it } from "vitest";
import { EMPTY_PUZZLE, findConflicts, isPuzzleLine, isValidHint, isValidSolution, moveSelection, parsePuzzle, replaceDigit, sharesRegion } from "../../src/puzzle";

const sample = "000260701680070090190004500820100040004602900050003028009300074040050036703018000";
const solution = "435269781682571493197834562826195347374682915951743628519326874248957136763418259";

function clues(entries: Record<number, string>): string {
  return Object.entries(entries).reduce((line, [index, digit]) => replaceDigit(line, Number(index), digit), EMPTY_PUZZLE);
}

describe("puzzle input", () => {
  it("starts with exactly 81 blank cells and accepts the canonical format", () => {
    expect(EMPTY_PUZZLE).toBe("0".repeat(81));
    expect(isPuzzleLine(sample)).toBe(true);
    expect(parsePuzzle(sample)).toBe(sample);
  });

  it("accepts whitespace between rows and digits", () => {
    const rows = Array.from({ length: 9 }, (_, row) => sample.slice(row * 9, row * 9 + 9));
    expect(parsePuzzle(`\n ${rows.join("\r\n")} \t`)).toBe(sample);
    expect(parsePuzzle([...sample].join(" "))).toBe(sample);
  });

  it.each(["", "12", "0".repeat(80), "0".repeat(82), `x${"0".repeat(80)}`, `１${"0".repeat(80)}`, `.${"0".repeat(80)}`])(
    "rejects a noncanonical pasted puzzle (%s)", (text) => expect(parsePuzzle(text)).toBeNull(),
  );

  it("requires an exact canonical string from the API", () => {
    expect(isPuzzleLine(`${sample}\n`)).toBe(false);
    expect(isPuzzleLine(null)).toBe(false);
    expect(isPuzzleLine({ puzzle: sample })).toBe(false);
  });
});

describe("manual editing", () => {
  it("replaces only the chosen cell and supports erasing", () => {
    const updated = replaceDigit(EMPTY_PUZZLE, 40, "7");
    expect(updated).toBe(`${"0".repeat(40)}7${"0".repeat(40)}`);
    expect(replaceDigit(updated, 40, "0")).toBe(EMPTY_PUZZLE);
    expect(replaceDigit(updated, 80, "9").charAt(80)).toBe("9");
  });

  it.each([-1, 81, 1.5])("rejects an invalid cell index %s", (index) => {
    expect(() => replaceDigit(EMPTY_PUZZLE, index, "1")).toThrow(RangeError);
  });

  it.each(["", "10", "x", "１"])("rejects an invalid cell digit %s", (digit) => {
    expect(() => replaceDigit(EMPTY_PUZZLE, 0, digit)).toThrow(RangeError);
  });
});

describe("conflict detection", () => {
  it("ignores blanks and accepts the original valid puzzle", () => {
    expect(findConflicts(EMPTY_PUZZLE)).toEqual(new Set());
    expect(findConflicts(sample)).toEqual(new Set());
    expect(findConflicts(solution)).toEqual(new Set());
  });

  it.each([
    [{ 0: "2", 8: "2" }, [0, 8]],
    [{ 0: "3", 72: "3" }, [0, 72]],
    [{ 0: "4", 10: "4" }, [0, 10]],
    [{ 0: "6", 1: "6", 2: "6", 40: "6" }, [0, 1, 2]],
  ] as [Record<number, string>, number[]][])("marks every conflicting clue in rows, columns and boxes", (entries, expected) => {
    expect(findConflicts(clues(entries))).toEqual(new Set(expected));
  });

  it("resolves conflicts when an offending clue is erased", () => {
    const conflict = clues({ 0: "7", 10: "7" });
    expect(findConflicts(replaceDigit(conflict, 10, "0")).size).toBe(0);
  });
});

describe("solution validation", () => {
  it("accepts a complete valid solution preserving all givens", () => {
    expect(isValidSolution(sample, solution)).toBe(true);
  });

  it.each([null, "", sample, "1".repeat(81), `${solution}\n`])("rejects incomplete, invalid or malformed results", (result) => {
    expect(isValidSolution(sample, result)).toBe(false);
  });

  it("rejects a complete Sudoku that contradicts an original clue", () => {
    const changed = replaceDigit(sample, 0, "2");
    expect(isValidSolution(changed, solution)).toBe(false);
    expect(isValidSolution("", solution)).toBe(false);
  });
});

describe("hint validation", () => {
  it("accepts one new digit in an empty cell, including the final digit", () => {
    expect(isValidHint(sample, replaceDigit(sample, 0, "4"))).toBe(true);
    expect(isValidHint(replaceDigit(solution, 80, "0"), solution)).toBe(true);
  });

  it.each([
    null, "12", `${sample}\n`, sample, solution,
    replaceDigit(sample, 3, "0"),
    replaceDigit(sample, 3, "3"),
    replaceDigit(sample, 0, "6"),
    replaceDigit(replaceDigit(sample, 3, "0"), 0, "4"),
  ])("rejects a malformed, unchanged, conflicting or multi-cell hint", (hint) => {
    expect(isValidHint(sample, hint)).toBe(false);
  });
});

describe("navigation", () => {
  it.each([
    [40, "ArrowUp", 31], [40, "ArrowDown", 49], [40, "ArrowLeft", 39], [40, "ArrowRight", 41],
    [0, "ArrowUp", 0], [0, "ArrowLeft", 0], [8, "ArrowRight", 8], [72, "ArrowDown", 72],
    [40, "Home", 36], [40, "End", 44], [40, "Tab", 40],
  ] as [number, string, number][])("moves within grid boundaries", (index, key, expected) => {
    expect(moveSelection(index, key)).toBe(expected);
  });

  it("identifies other cells in the same row, column or box", () => {
    expect(sharesRegion(0, 8)).toBe(true);
    expect(sharesRegion(0, 72)).toBe(true);
    expect(sharesRegion(0, 10)).toBe(true);
    expect(sharesRegion(0, 40)).toBe(false);
  });
});
