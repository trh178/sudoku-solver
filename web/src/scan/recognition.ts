import type { CellGlyph } from "./cells";
import { createDigitClassifier } from "./classifier";
import type { Corners } from "./geometry";
import { rectifyGrid } from "./vision";

export interface DigitReading {
  text: string;
  confidence: number;
}

export interface GridReading {
  puzzle: string;
  uncertain: number[];
}

export interface ScanResult extends GridReading {
  photo: string;
}

export function interpretDigit(reading: DigitReading): { digit: string; uncertain: boolean } {
  const digit = reading.text.trim();
  if (!/^[1-9]$/.test(digit)) return { digit: "0", uncertain: true };
  return { digit, uncertain: !Number.isFinite(reading.confidence) || reading.confidence < 80 };
}

export async function readGrid(
  glyphs: CellGlyph[],
  recognize: (pixels: Uint8ClampedArray) => Promise<DigitReading>,
  onProgress: (completed: number, total: number) => void,
  signal: AbortSignal,
): Promise<GridReading> {
  if (glyphs.length !== 81) throw new Error("Expected a 9×9 grid.");
  const digits: string[] = [];
  const uncertain: number[] = [];
  const total = glyphs.filter((glyph) => glyph.pixels !== null).length;
  let completed = 0;
  onProgress(completed, total);

  for (const [index, glyph] of glyphs.entries()) {
    signal.throwIfAborted();
    let digit = "0";
    let needsReview = glyph.uncertain;

    if (glyph.pixels !== null) {
      const reading = interpretDigit(await recognize(glyph.pixels));
      signal.throwIfAborted();
      digit = reading.digit;
      needsReview ||= reading.uncertain;
      onProgress(++completed, total);
    }

    digits.push(digit);
    if (needsReview) uncertain.push(index);
  }

  return { puzzle: digits.join(""), uncertain };
}

function canvasForImage(image: ImageData): HTMLCanvasElement {
  const canvas = document.createElement("canvas");
  canvas.width = image.width;
  canvas.height = image.height;
  const context = canvas.getContext("2d");
  if (!context) throw new Error("Image processing is unavailable in this browser.");
  context.putImageData(image, 0, 0);
  return canvas;
}

export async function recognizePhoto(
  image: ImageData,
  corners: Corners,
  onStatus: (message: string) => void,
  signal: AbortSignal,
): Promise<ScanResult> {
  onStatus("Straightening the grid…");
  const rectified = await rectifyGrid(image, corners);
  signal.throwIfAborted();
  const photo = canvasForImage(rectified.image).toDataURL("image/jpeg", 0.9);

  onStatus("Loading digit recognition…");
  const { default: model } = await import("./digit-model.json");
  signal.throwIfAborted();
  const classify = createDigitClassifier(model);
  const result = await readGrid(rectified.glyphs, async (pixels) => classify(pixels),
    (completed, total) => onStatus(`Reading digits… ${completed} of ${total}`), signal);
  return { ...result, photo };
}
