import "./styles.css";
import { createApi } from "./api";
import { EMPTY_PUZZLE, findConflicts, moveSelection, parsePuzzle, replaceDigit, sharesRegion } from "./puzzle";

function element<T extends HTMLElement>(id: string): T {
  const found = document.getElementById(id);
  if (!found) throw new Error(`Missing element: ${id}`);
  return found as T;
}

const api = createApi(import.meta.env.VITE_API_BASE_URL?.trim() || "/api");
const board = element<HTMLDivElement>("board");
const keypad = element<HTMLDivElement>("keypad");
const boardTitle = element("board-title");
const clueCount = element("clue-count");
const selectedCell = element("selected-cell");
const status = element("status");
const legend = element("legend");
const solveButton = element<HTMLButtonElement>("solve");
const randomButton = element<HTMLButtonElement>("random");
const randomLabel = element("random-label");
const editButton = element<HTMLButtonElement>("edit");
const copyInput = element<HTMLButtonElement>("copy-input");
const copySolution = element<HTMLButtonElement>("copy-solution");
const pastePanel = element<HTMLDetailsElement>("paste-panel");
const pasteInput = element<HTMLTextAreaElement>("paste-input");
const pasteError = element("paste-error");
const copyFallback = element("copy-fallback");
const copyOutput = element<HTMLTextAreaElement>("copy-output");

type Tone = "info" | "success" | "error";
type RequestKind = "solve" | "generate";
interface PendingRequest {
  kind: RequestKind;
  controller: AbortController;
}

const entryInstruction = "Tap a cell, then choose a digit.";
let puzzle = EMPTY_PUZZLE;
let solution: string | null = null;
let selected = 0;
let pending: PendingRequest | null = null;
let notice = { text: entryInstruction, tone: "info" as Tone };
const cells: HTMLButtonElement[] = [];

function setNotice(text: string, tone: Tone = "info"): void {
  notice = { text, tone };
}

function cancelRequest(): void {
  pending?.controller.abort();
  pending = null;
}

function hideCopyFallback(): void {
  copyFallback.hidden = true;
  copyOutput.value = "";
}

function render(): void {
  const conflicts = findConflicts(puzzle);
  const displayed = solution ?? puzzle;
  const count = [...puzzle].filter((digit) => digit !== "0").length;

  cells.forEach((cell, index) => {
    const digit = displayed.charAt(index);
    const kind = puzzle.charAt(index) !== "0" ? "clue" : solution ? "solution" : "empty";
    const value = kind === "empty" ? "empty" : `${kind} ${digit}`;
    const conflicting = conflicts.has(index);
    const row = Math.floor(index / 9) + 1;
    const column = index % 9 + 1;

    cell.textContent = digit === "0" ? "" : digit;
    cell.dataset.digit = digit;
    cell.dataset.kind = kind;
    cell.classList.toggle("is-selected", index === selected);
    cell.classList.toggle("is-peer", index !== selected && sharesRegion(index, selected));
    cell.classList.toggle("has-conflict", conflicting);
    cell.tabIndex = index === selected ? 0 : -1;
    cell.setAttribute("aria-selected", String(index === selected));
    cell.setAttribute("aria-invalid", String(conflicting));
    cell.setAttribute("aria-label", `Row ${row}, column ${column}, ${value}${conflicting ? ", conflicting clue" : ""}`);
  });

  boardTitle.textContent = solution ? "Solution" : "Enter puzzle";
  clueCount.textContent = `${count} ${count === 1 ? "clue" : "clues"}`;
  selectedCell.textContent = `Row ${Math.floor(selected / 9) + 1} · Column ${selected % 9 + 1}`;
  legend.hidden = solution === null;
  status.textContent = conflicts.size ? "Resolve the highlighted duplicate clues before solving." : notice.text;
  status.dataset.tone = conflicts.size ? "error" : notice.tone;

  solveButton.disabled = pending !== null || conflicts.size > 0 || solution !== null;
  solveButton.textContent = pending?.kind === "solve" ? "Solving…" : solution ? "Solved" : "Solve puzzle";
  randomButton.disabled = pending?.kind === "generate";
  randomLabel.textContent = pending?.kind === "generate" ? "Loading…" : "Random puzzle";
  editButton.hidden = solution === null;
  copyInput.disabled = pending !== null;
  copySolution.disabled = solution === null || pending !== null;
}

function focusSelection(): void {
  cells[selected].focus({ preventScroll: true });
}

function selectCell(index: number): void {
  selected = index;
  render();
  focusSelection();
}

function loadPuzzle(line: string, message: string, initialSelection: number): void {
  cancelRequest();
  puzzle = line;
  solution = null;
  selected = initialSelection;
  hideCopyFallback();
  setNotice(message);
  render();
}

function enterDigit(digit: string): void {
  loadPuzzle(replaceDigit(puzzle, selected, digit), entryInstruction, selected);
  focusSelection();
}

function startRequest(kind: RequestKind): PendingRequest {
  cancelRequest();
  hideCopyFallback();
  const request = { kind, controller: new AbortController() };
  pending = request;
  setNotice(kind === "solve" ? "Solving your puzzle…" : "Loading a random puzzle…");
  render();
  return request;
}

function finishRequest(request: PendingRequest): void {
  if (pending !== request) return;
  pending = null;
  render();
}

function reportRequestError(request: PendingRequest, error: unknown): void {
  if (pending !== request) return;
  const message = error instanceof Error ? error.message : "Something went wrong. Try again.";
  setNotice(message, "error");
}

async function solvePuzzle(): Promise<void> {
  if (pending || solution || findConflicts(puzzle).size > 0) return;
  const request = startRequest("solve");

  try {
    const solved = await api.solve(puzzle, request.controller.signal);
    if (pending !== request) return;
    solution = solved;
    setNotice("Puzzle solved. Copy the solution or edit your clues.", "success");
  } catch (error) {
    reportRequestError(request, error);
  } finally {
    finishRequest(request);
  }
}

async function generatePuzzle(): Promise<void> {
  const request = startRequest("generate");

  try {
    const generated = await api.generate(request.controller.signal);
    if (pending !== request) return;
    clearPasteError();
    pastePanel.open = false;
    pasteInput.value = "";
    loadPuzzle(generated, "Random puzzle loaded. Review the clues or solve.", Math.max(0, generated.indexOf("0")));
    focusSelection();
  } catch (error) {
    reportRequestError(request, error);
  } finally {
    finishRequest(request);
  }
}

function clearPasteError(): void {
  pasteInput.removeAttribute("aria-invalid");
  pasteError.hidden = true;
  pasteError.textContent = "";
}

function loadPastedPuzzle(): void {
  const line = parsePuzzle(pasteInput.value);
  if (line === null) {
    pasteInput.setAttribute("aria-invalid", "true");
    pasteError.hidden = false;
    pasteError.textContent = "Enter exactly 81 digits from 0 to 9.";
    pasteInput.focus();
    return;
  }

  clearPasteError();
  pastePanel.open = false;
  pasteInput.value = "";
  loadPuzzle(line, "Puzzle loaded. Review the clues or solve.", Math.max(0, line.indexOf("0")));
  focusSelection();
}

async function copyLine(kind: "input" | "solution"): Promise<void> {
  const currentLine = () => kind === "input" ? puzzle : solution;
  const line = currentLine();
  if (line === null) return;

  hideCopyFallback();
  try {
    await navigator.clipboard.writeText(line);
    if (currentLine() !== line || pending) return;
    setNotice(kind === "input" ? "Input copied." : "Solution copied.", "success");
    render();
  } catch {
    if (currentLine() !== line || pending) return;
    copyOutput.value = line;
    copyFallback.hidden = false;
    setNotice("Clipboard unavailable. Select and copy the line below.");
    render();
    copyOutput.focus();
    copyOutput.select();
  }
}

for (let row = 0; row < 9; row++) {
  const rowElement = document.createElement("div");
  rowElement.className = "board-row";
  rowElement.setAttribute("role", "row");
  rowElement.setAttribute("aria-rowindex", String(row + 1));

  for (let column = 0; column < 9; column++) {
    const index = row * 9 + column;
    const cell = document.createElement("button");
    cell.type = "button";
    cell.className = "cell";
    cell.setAttribute("role", "gridcell");
    cell.setAttribute("aria-colindex", String(column + 1));
    cell.addEventListener("click", () => selectCell(index));
    cell.addEventListener("focus", () => {
      if (selected !== index) {
        selected = index;
        render();
      }
    });
    rowElement.append(cell);
    cells.push(cell);
  }
  board.append(rowElement);
}

for (const digit of "1234567890") {
  const button = document.createElement("button");
  button.type = "button";
  button.className = digit === "0" ? "key erase-key" : "key";
  button.textContent = digit === "0" ? "Erase" : digit;
  if (digit === "0") button.setAttribute("aria-label", "Erase selected cell");
  button.addEventListener("click", () => enterDigit(digit));
  keypad.append(button);
}

board.addEventListener("keydown", (event) => {
  if (event.altKey || event.ctrlKey || event.metaKey) return;

  if (/^[0-9]$/.test(event.key)) {
    event.preventDefault();
    enterDigit(event.key);
  } else if (event.key === "Backspace" || event.key === "Delete") {
    event.preventDefault();
    enterDigit("0");
  } else if (["ArrowUp", "ArrowDown", "ArrowLeft", "ArrowRight", "Home", "End"].includes(event.key)) {
    event.preventDefault();
    selectCell(moveSelection(selected, event.key));
  }
});

solveButton.addEventListener("click", () => { void solvePuzzle(); });
randomButton.addEventListener("click", () => { void generatePuzzle(); });
element("clear").addEventListener("click", () => {
  clearPasteError();
  pastePanel.open = false;
  pasteInput.value = "";
  loadPuzzle(EMPTY_PUZZLE, "Board cleared. Tap a cell to enter a clue.", 0);
  focusSelection();
});
editButton.addEventListener("click", () => {
  loadPuzzle(puzzle, entryInstruction, selected);
  focusSelection();
});
pasteInput.addEventListener("input", clearPasteError);
element("load-puzzle").addEventListener("click", loadPastedPuzzle);
copyInput.addEventListener("click", () => { void copyLine("input"); });
copySolution.addEventListener("click", () => { void copyLine("solution"); });

render();
