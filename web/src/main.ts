import "./styles.css";
import { createApi } from "./api";
import { EMPTY_PUZZLE, findConflicts, moveSelection, parsePuzzle, replaceDigit, sharesRegion } from "./puzzle";
import { setupScanDialog } from "./scan/dialog";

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
const hintButton = element<HTMLButtonElement>("hint");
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
const scanReview = element("scan-review");
const scanReviewPhoto = element<HTMLImageElement>("scan-review-photo");
const scanReviewHelp = element("scan-review-help");
const confirmScan = element<HTMLButtonElement>("confirm-scan");
const photoDialog = element<HTMLDialogElement>("scan-photo-dialog");
const fullPhoto = element<HTMLImageElement>("scan-full-photo");

type Tone = "info" | "success" | "error";
type RequestKind = "solve" | "generate" | "hint";
interface PendingRequest {
  kind: RequestKind;
  controller: AbortController;
}

const entryInstruction = "Tap a cell, then choose a digit.";
let puzzle = EMPTY_PUZZLE;
let solution: string | null = null;
let selected = 0;
let pending: PendingRequest | null = null;
let review: { uncertain: Set<number> } | null = null;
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
    const uncertain = review?.uncertain.has(index) ?? false;
    const row = Math.floor(index / 9) + 1;
    const column = index % 9 + 1;

    cell.textContent = digit === "0" ? "" : digit;
    cell.dataset.digit = digit;
    cell.dataset.kind = kind;
    cell.classList.toggle("is-selected", index === selected);
    cell.classList.toggle("is-peer", index !== selected && sharesRegion(index, selected));
    cell.classList.toggle("has-conflict", conflicting);
    cell.classList.toggle("needs-review", uncertain);
    cell.tabIndex = index === selected ? 0 : -1;
    cell.setAttribute("aria-selected", String(index === selected));
    cell.setAttribute("aria-invalid", String(conflicting));
    cell.setAttribute("aria-label", `Row ${row}, column ${column}, ${value}${conflicting ? ", conflicting clue" : ""}${uncertain ? ", check scanned digit" : ""}`);
  });

  boardTitle.textContent = solution ? "Solution" : "Enter puzzle";
  clueCount.textContent = `${count} ${count === 1 ? "clue" : "clues"}`;
  selectedCell.textContent = `Row ${Math.floor(selected / 9) + 1} · Column ${selected % 9 + 1}`;
  legend.hidden = solution === null;
  status.textContent = conflicts.size ? "Resolve the highlighted duplicate clues before requesting a hint or solving." : notice.text;
  status.dataset.tone = conflicts.size ? "error" : notice.tone;

  scanReview.hidden = review === null;
  if (review) {
    const count = review.uncertain.size;
    scanReviewHelp.textContent = count > 0
      ? `${count} ${count === 1 ? "cell needs" : "cells need"} review. Select each highlighted cell and enter the digit or erase it.`
      : "Compare the grid with the photo. Correct any clues, then confirm.";
    confirmScan.disabled = count > 0 || conflicts.size > 0;
  }
  solveButton.disabled = pending !== null || conflicts.size > 0 || solution !== null || review !== null;
  solveButton.textContent = pending?.kind === "solve" ? "Solving…" : solution ? "Solved" : "Solve puzzle";
  hintButton.disabled = solveButton.disabled || count === 0 || count === 81;
  hintButton.textContent = pending?.kind === "hint" ? "Finding hint…" : "Get hint";
  randomButton.disabled = pending?.kind === "generate";
  randomLabel.textContent = pending?.kind === "generate" ? "Loading…" : "Random puzzle";
  editButton.hidden = solution === null;
  copyInput.disabled = pending !== null || review !== null;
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

function discardScanReview(): void {
  review = null;
  scanReviewPhoto.removeAttribute("src");
  fullPhoto.removeAttribute("src");
}

function loadPuzzle(line: string, message: string, initialSelection: number, keepReview = false): void {
  cancelRequest();
  if (!keepReview) discardScanReview();
  puzzle = line;
  solution = null;
  selected = initialSelection;
  hideCopyFallback();
  setNotice(message);
  render();
}

function enterDigit(digit: string): void {
  review?.uncertain.delete(selected);
  loadPuzzle(replaceDigit(puzzle, selected, digit), entryInstruction, selected, true);
  focusSelection();
}

function startRequest(kind: RequestKind): PendingRequest {
  cancelRequest();
  hideCopyFallback();
  const request = { kind, controller: new AbortController() };
  pending = request;
  const messages = { solve: "Solving your puzzle…", generate: "Loading a random puzzle…", hint: "Finding a hint…" };
  setNotice(messages[kind]);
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
  if (pending || solution || review || findConflicts(puzzle).size > 0) return;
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

async function hintPuzzle(): Promise<void> {
  if (pending || solution || review || puzzle === EMPTY_PUZZLE || !puzzle.includes("0") || findConflicts(puzzle).size > 0) return;
  const request = startRequest("hint");

  try {
    const hinted = await api.hint(puzzle, request.controller.signal);
    if (pending !== request) return;
    selected = [...puzzle].findIndex((digit, index) => digit !== hinted.charAt(index));
    puzzle = hinted;
    const row = Math.floor(selected / 9) + 1;
    const column = selected % 9 + 1;
    const message = `Hint: row ${row}, column ${column} is ${puzzle.charAt(selected)}.`;
    setNotice(puzzle.includes("0") ? message : `${message} Puzzle complete!`, "success");
    focusSelection();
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
hintButton.addEventListener("click", () => { void hintPuzzle(); });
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

setupScanDialog((result) => {
  discardScanReview();
  review = { uncertain: new Set(result.uncertain) };
  scanReviewPhoto.src = result.photo;
  fullPhoto.src = result.photo;
  const first = result.uncertain[0] ?? Math.max(0, result.puzzle.indexOf("0"));
  loadPuzzle(result.puzzle, "Review the scanned clues before solving.", first, true);
  focusSelection();
});

confirmScan.addEventListener("click", () => {
  if (!review || review.uncertain.size || findConflicts(puzzle).size) return;
  discardScanReview();
  setNotice("Scanned puzzle confirmed. Ready to solve.", "success");
  render();
  focusSelection();
});
element("scan-photo-zoom").addEventListener("click", () => { if (review) photoDialog.showModal(); });
element("scan-photo-close").addEventListener("click", () => photoDialog.close());

render();
