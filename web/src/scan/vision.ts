import { extractGridGlyphs } from "./cells";
import type { CellGlyph } from "./cells";
import { orderCorners, validCorners } from "./geometry";
import type { Corners, Point } from "./geometry";
import type { Mat } from "@techstark/opencv-js";

type Cv = typeof import("@techstark/opencv-js");
type CvModule = Cv & { onRuntimeInitialized?: () => void; then?: (ready: (cv: Cv) => void) => void };

// Some OpenCV builds expose an Emscripten thenable which resolves with itself.
// Wrap the initialized runtime to avoid having Promise resolution assimilate it.
let loading: Promise<{ cv: Cv }> | undefined;

function openCv(): Promise<{ cv: Cv }> {
  if (!loading) {
    loading = new Promise<{ cv: Cv }>((resolve, reject) => {
      const scope = window as unknown as { cv?: CvModule };
      const script = document.createElement("script");
      const finish = (cv: Cv) => { clearTimeout(timer); resolve({ cv }); };
      const fail = () => {
        clearTimeout(timer);
        script.remove();
        reject(new Error("The image processing engine could not load. Try again."));
      };
      const timer = window.setTimeout(fail, 30_000);
      const initialize = () => {
        const module = scope.cv;
        if (!module) return fail();
        if (typeof module.Mat === "function") finish(module);
        else if (typeof module.then === "function") module.then(finish);
        else module.onRuntimeInitialized = () => finish(module);
      };

      if (scope.cv) initialize();
      else {
        script.src = new URL(`${import.meta.env.BASE_URL}ocr/opencv.js`, window.location.origin).href;
        script.async = true;
        script.onload = initialize;
        script.onerror = fail;
        document.head.append(script);
      }
    }).catch((error) => {
      loading = undefined;
      throw error;
    });
  }
  return loading;
}

function threshold(cv: Cv, source: Mat, blockSize: number, contrast: number): Mat {
  const grayscale = new cv.Mat();
  const blurred = new cv.Mat();
  const mask = new cv.Mat();
  try {
    cv.cvtColor(source, grayscale, cv.COLOR_RGBA2GRAY);
    cv.GaussianBlur(grayscale, blurred, new cv.Size(3, 3), 0);
    cv.adaptiveThreshold(blurred, mask, 255, cv.ADAPTIVE_THRESH_GAUSSIAN_C, cv.THRESH_BINARY_INV, blockSize, contrast);
    return mask;
  } catch (error) {
    mask.delete();
    throw error;
  } finally {
    grayscale.delete();
    blurred.delete();
  }
}

function warp(cv: Cv, source: Mat, corners: Corners, size: number): Mat {
  const from = cv.matFromArray(4, 1, cv.CV_32FC2, corners.flatMap(({ x, y }) => [x * (source.cols - 1), y * (source.rows - 1)]));
  const to = cv.matFromArray(4, 1, cv.CV_32FC2, [0, 0, size - 1, 0, size - 1, size - 1, 0, size - 1]);
  const transform = cv.getPerspectiveTransform(from, to);
  const result = new cv.Mat();
  try {
    cv.warpPerspective(source, result, transform, new cv.Size(size, size), cv.INTER_LINEAR, cv.BORDER_REPLICATE);
    return result;
  } catch (error) {
    result.delete();
    throw error;
  } finally {
    from.delete();
    to.delete();
    transform.delete();
  }
}

interface Candidate {
  corners: Corners;
  area: number;
}

function findCandidates(cv: Cv, mask: Mat): Candidate[] {
  const contours = new cv.MatVector();
  const hierarchy = new cv.Mat();
  const candidates: Candidate[] = [];
  try {
    cv.findContours(mask, contours, hierarchy, cv.RETR_LIST, cv.CHAIN_APPROX_SIMPLE);
    const imageArea = mask.cols * mask.rows;

    for (let index = 0; index < contours.size(); index++) {
      const contour = contours.get(index);
      const polygon = new cv.Mat();
      try {
        const area = cv.contourArea(contour) / imageArea;
        if (area < 0.055) continue;
        const perimeter = cv.arcLength(contour, true);
        for (const tolerance of [0.015, 0.025, 0.04]) {
          cv.approxPolyDP(contour, polygon, tolerance * perimeter, true);
          if (polygon.rows !== 4 || !cv.isContourConvex(polygon)) continue;
          const points: Point[] = Array.from({ length: 4 }, (_, i) => ({
            x: polygon.data32S[i * 2] / (mask.cols - 1),
            y: polygon.data32S[i * 2 + 1] / (mask.rows - 1),
          }));
          const corners = orderCorners(points);
          if (validCorners(corners)) candidates.push({ corners, area });
          break;
        }
      } finally {
        contour.delete();
        polygon.delete();
      }
    }
    return candidates;
  } finally {
    contours.delete();
    hierarchy.delete();
  }
}

// A large rectangle alone might be a newspaper page. Check that the four
// corners also produce the expected regularly spaced 9x9 grid lines.
function gridScore(mask: Mat): number {
  const size = mask.rows;
  const data = mask.data;
  const margin = Math.round(size * 0.06);
  const length = size - margin * 2;
  let total = 0;

  for (const horizontal of [true, false]) {
    let strongLines = 0;
    for (let line = 1; line < 9; line++) {
      const expected = Math.round((size - 1) * line / 9);
      const radius = Math.round(size / 9 * 0.18);
      let best = 0;
      for (let position = expected - radius; position <= expected + radius; position++) {
        let count = 0;
        for (let along = margin; along < size - margin; along++) {
          const index = horizontal ? position * size + along : along * size + position;
          if (data[index] > 127) count++;
        }
        best = Math.max(best, count / length);
      }
      if (best >= 0.42) strongLines++;
      total += best;
    }
    if (strongLines < 5) return 0;
  }
  return total / 16;
}

export async function detectGrid(image: ImageData): Promise<Corners | null> {
  const { cv } = await openCv();
  const source = cv.matFromImageData(image);
  const blockSize = Math.max(15, Math.round(Math.min(image.width, image.height) / 25) | 1);
  const mask = threshold(cv, source, blockSize, 6);
  const closed = new cv.Mat();
  const kernel = cv.getStructuringElement(cv.MORPH_RECT, new cv.Size(3, 3));
  try {
    cv.morphologyEx(mask, closed, cv.MORPH_CLOSE, kernel);
    const candidates = [...findCandidates(cv, closed), ...findCandidates(cv, mask)]
      .sort((a, b) => b.area - a.area).slice(0, 24);

    let best: Corners | null = null;
    let bestScore = 0.55;
    for (const candidate of candidates) {
      const rectified = warp(cv, mask, candidate.corners, 270);
      try {
        const score = gridScore(rectified) + candidate.area * 0.04;
        if (score > bestScore) {
          best = candidate.corners;
          bestScore = score;
        }
      } finally {
        rectified.delete();
      }
    }
    return best;
  } finally {
    kernel.delete();
    closed.delete();
    mask.delete();
    source.delete();
  }
}

export interface RectifiedGrid {
  image: ImageData;
  glyphs: CellGlyph[];
}

export async function rectifyGrid(image: ImageData, corners: Corners): Promise<RectifiedGrid> {
  if (!validCorners(corners)) throw new Error("Adjust the four corners so they surround the puzzle.");
  const { cv } = await openCv();
  const source = cv.matFromImageData(image);
  const size = 720; // 80 pixels per cell after rectification.
  const rectified = warp(cv, source, corners, size);
  const mask = threshold(cv, rectified, 51, 7);
  try {
    return {
      image: new ImageData(new Uint8ClampedArray(rectified.data), size, size),
      glyphs: extractGridGlyphs(mask.data, size),
    };
  } finally {
    mask.delete();
    rectified.delete();
    source.delete();
  }
}
