export const EMPTY_PUZZLE = "0".repeat(81);

export function isPuzzleLine(value: unknown): value is string {
  return typeof value === "string" && value.length === 81 && /^[0-9]+$/.test(value);
}

export function parsePuzzle(text: string): string | null {
  const line = text.replace(/\s/g, "");
  return isPuzzleLine(line) ? line : null;
}

export function replaceDigit(puzzle: string, index: number, digit: string): string {
  if (!Number.isInteger(index) || index < 0 || index >= 81) {
    throw new RangeError("Cell index must be between 0 and 80.");
  }
  if (digit.length !== 1 || !/^[0-9]$/.test(digit)) {
    throw new RangeError("A cell must contain one digit between 0 and 9.");
  }
  return puzzle.slice(0, index) + digit + puzzle.slice(index + 1);
}

const rows = Array.from({ length: 9 }, (_, row) =>
  Array.from({ length: 9 }, (_, col) => row * 9 + col),
);
const columns = Array.from({ length: 9 }, (_, col) =>
  Array.from({ length: 9 }, (_, row) => row * 9 + col),
);
const boxes = Array.from({ length: 9 }, (_, box) =>
  Array.from({ length: 9 }, (_, cell) =>
    (Math.floor(box / 3) * 3 + Math.floor(cell / 3)) * 9 + (box % 3) * 3 + (cell % 3),
  ),
);

export function findConflicts(puzzle: string): Set<number> {
  const conflicts = new Set<number>();

  for (const region of [...rows, ...columns, ...boxes]) {
    const seen = new Map<string, number>();
    for (const index of region) {
      const digit = puzzle.charAt(index);
      if (digit === "0") continue;

      const previous = seen.get(digit);
      if (previous !== undefined) {
        conflicts.add(previous);
        conflicts.add(index);
      } else {
        seen.set(digit, index);
      }
    }
  }

  return conflicts;
}

export function isValidSolution(puzzle: string, solution: unknown): solution is string {
  if (!isPuzzleLine(puzzle) || !isPuzzleLine(solution) || solution.includes("0") || findConflicts(solution).size > 0) {
    return false;
  }
  return [...puzzle].every((digit, index) => digit === "0" || digit === solution.charAt(index));
}

export function isValidHint(puzzle: string, hint: unknown): hint is string {
  if (!isPuzzleLine(puzzle) || !isPuzzleLine(hint) || findConflicts(hint).size > 0) {
    return false;
  }
  const changes = [...puzzle].filter((digit, index) => digit !== hint.charAt(index));
  return changes.length === 1 && changes[0] === "0";
}

export function moveSelection(index: number, key: string): number {
  const row = Math.floor(index / 9);
  const col = index % 9;

  switch (key) {
    case "ArrowUp": return row > 0 ? index - 9 : index;
    case "ArrowDown": return row < 8 ? index + 9 : index;
    case "ArrowLeft": return col > 0 ? index - 1 : index;
    case "ArrowRight": return col < 8 ? index + 1 : index;
    case "Home": return row * 9;
    case "End": return row * 9 + 8;
    default: return index;
  }
}

export function sharesRegion(first: number, second: number): boolean {
  const firstRow = Math.floor(first / 9);
  const firstCol = first % 9;
  const secondRow = Math.floor(second / 9);
  const secondCol = second % 9;

  return firstRow === secondRow || firstCol === secondCol || (
    Math.floor(firstRow / 3) === Math.floor(secondRow / 3) &&
    Math.floor(firstCol / 3) === Math.floor(secondCol / 3)
  );
}
