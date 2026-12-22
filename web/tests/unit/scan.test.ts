import { describe, expect, it, vi } from "vitest";
import { defaultCorners, moveCorner, orderCorners, validCorners } from "../../src/scan/geometry";
import type { Corners } from "../../src/scan/geometry";
import { extractGlyph, extractGridGlyphs, GLYPH_SIZE, gridLines } from "../../src/scan/cells";
import type { CellGlyph } from "../../src/scan/cells";
import { interpretDigit, readGrid } from "../../src/scan/recognition";
import { createDigitClassifier, glyphFeatures } from "../../src/scan/classifier";
import model from "../../src/scan/digit-model.json";

describe("crop geometry", () => {
  it("orders points clockwise from the top left regardless of input order", () => {
    const corners: Corners = [{ x: .1, y: .2 }, { x: .85, y: .12 }, { x: .9, y: .85 }, { x: .15, y: .91 }];
    expect(orderCorners([corners[2], corners[0], corners[3], corners[1]])).toEqual(corners);
    expect(validCorners(corners)).toBe(true);
  });

  it("creates a centered square in image pixels for both orientations", () => {
    for (const [width, height] of [[1200, 800], [800, 1200]]) {
      const corners = defaultCorners(width, height);
      expect(validCorners(corners)).toBe(true);
      expect((corners[1].x - corners[0].x) * width).toBeCloseTo((corners[3].y - corners[0].y) * height);
    }
  });

  it("clamps a dragged corner and rejects crossed or collapsed corners", () => {
    const corners = defaultCorners(1000, 1000);
    expect(moveCorner(corners, 0, { x: -1, y: 2 })[0]).toEqual({ x: 0, y: 1 });
    expect(validCorners(moveCorner(corners, 0, corners[2]))).toBe(false);
    expect(validCorners([corners[0], corners[2], corners[1], corners[3]])).toBe(false);
  });
});

describe("cell isolation", () => {
  const size = 720;
  const bounds = { left: 0, right: 80, top: 0, bottom: 80 };

  function maskWithRectangle(left: number, top: number, right: number, bottom: number): Uint8Array {
    const mask = new Uint8Array(size * size);
    for (let y = top; y <= bottom; y++) {
      for (let x = left; x <= right; x++) mask[y * size + x] = 255;
    }
    return mask;
  }

  it("ignores grid borders in an empty cell", () => {
    const mask = maskWithRectangle(0, 0, 80, 3);
    for (let y = 0; y <= 80; y++) mask[y * size] = 255;
    expect(extractGlyph(mask, size, bounds)).toEqual({ pixels: null, uncertain: false });
  });

  it("normalizes a centered occupied cell to a padded black digit on white", () => {
    const glyph = extractGlyph(maskWithRectangle(34, 20, 44, 58), size, bounds);
    expect(glyph.uncertain).toBe(false);
    expect(glyph.pixels?.length).toBe(GLYPH_SIZE * GLYPH_SIZE);
    expect(glyph.pixels?.[0]).toBe(255);
    expect(glyph.pixels?.[Math.floor(GLYPH_SIZE / 2) * GLYPH_SIZE + Math.floor(GLYPH_SIZE / 2)]).toBe(0);
  });

  it("flags multiple substantial ink components for manual review", () => {
    const mask = maskWithRectangle(18, 20, 29, 55);
    for (let y = 20; y <= 55; y++) for (let x = 48; x <= 59; x++) mask[y * size + x] = 255;
    const glyph = extractGlyph(mask, size, bounds);
    expect(glyph.pixels).not.toBeNull();
    expect(glyph.uncertain).toBe(true);
  });

  it("returns 81 cells and finds a slightly shifted grid line", () => {
    const mask = maskWithRectangle(83, 0, 83, 719);
    expect(gridLines(mask, size, false)[1]).toBe(83);
    expect(extractGridGlyphs(mask, size)).toHaveLength(81);
  });
});

describe("recognition mapping", () => {
  const pixels = new Uint8ClampedArray(GLYPH_SIZE * GLYPH_SIZE);
  const empty: CellGlyph = { pixels: null, uncertain: false };

  it("retains low-confidence digits and flags missing or invalid results", () => {
    expect(interpretDigit({ text: "7\n", confidence: 96 })).toEqual({ digit: "7", uncertain: false });
    expect(interpretDigit({ text: "2", confidence: 65 })).toEqual({ digit: "2", uncertain: true });
    expect(interpretDigit({ text: "29", confidence: 99 })).toEqual({ digit: "0", uncertain: true });
    expect(interpretDigit({ text: "", confidence: 0 })).toEqual({ digit: "0", uncertain: true });
  });

  it("reads only occupied cells in row-major order and retains uncertain blanks", async () => {
    const glyphs = Array.from({ length: 81 }, () => empty);
    glyphs[2] = { pixels, uncertain: false };
    glyphs[42] = { pixels: null, uncertain: true };
    glyphs[80] = { pixels, uncertain: true };
    const recognize = vi.fn().mockResolvedValueOnce({ text: "6", confidence: 95 }).mockResolvedValueOnce({ text: "9", confidence: 99 });
    const progress = vi.fn();
    const result = await readGrid(glyphs, recognize, progress, new AbortController().signal);
    expect(result.puzzle).toBe(`006${"0".repeat(77)}9`);
    expect(result.uncertain).toEqual([42, 80]);
    expect(recognize).toHaveBeenCalledTimes(2);
    expect(progress.mock.calls).toEqual([[0, 2], [1, 2], [2, 2]]);
  });

  it("cancels before reading any additional cells", async () => {
    const controller = new AbortController();
    const glyphs = Array.from({ length: 81 }, () => ({ pixels, uncertain: false }));
    const recognize = vi.fn(async () => { controller.abort(); return { text: "5", confidence: 98 }; });
    await expect(readGrid(glyphs, recognize, () => {}, controller.signal)).rejects.toHaveProperty("name", "AbortError");
    expect(recognize).toHaveBeenCalledTimes(1);
  });
});

describe("printed-digit classifier", () => {
  it("pools black foreground pixels into the corresponding feature blocks", () => {
    const pixels = new Uint8ClampedArray(GLYPH_SIZE ** 2).fill(255);
    for (let y = 0; y < 4; y++) pixels.fill(0, y * GLYPH_SIZE, y * GLYPH_SIZE + 4);
    const features = glyphFeatures(pixels, 24);
    expect(features).toHaveLength(576);
    expect(features[0]).toBe(1);
    expect(features.slice(1).every((value) => value === 0)).toBe(true);
  });

  it("evaluates encoded weights, biases and softmax in class order", () => {
    const encode = (numbers: number[]) => {
      const buffer = Buffer.alloc(numbers.length * 4);
      numbers.forEach((number, index) => buffer.writeFloatLE(number, index * 4));
      return buffer.toString("base64");
    };
    const classify = createDigitClassifier({ featureSize: 1, classes: "16", layers: [
      { inputs: 1, outputs: 2, weights: encode([0, 12]), biases: encode([4, 0]) },
    ] });
    expect(classify(new Uint8ClampedArray(GLYPH_SIZE ** 2).fill(255)).text).toBe("1");
    const reading = classify(new Uint8ClampedArray(GLYPH_SIZE ** 2));
    expect(reading.text).toBe("6");
    expect(reading.confidence).toBeGreaterThan(99);
  });

  it("loads the shipped nine-class model and produces a finite probability", () => {
    const pixels = new Uint8ClampedArray(GLYPH_SIZE ** 2).fill(255);
    for (let y = 16; y < 80; y++) pixels.fill(0, y * GLYPH_SIZE + 43, y * GLYPH_SIZE + 53);
    expect(model.classes).toBe("123456789");
    const reading = createDigitClassifier(model)(pixels);
    expect(reading.text).toMatch(/^[1-9]$/);
    expect(reading.confidence).toBeGreaterThanOrEqual(100 / 9);
    expect(reading.confidence).toBeLessThanOrEqual(100);
  });
});
