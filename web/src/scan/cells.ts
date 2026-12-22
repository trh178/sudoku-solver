export const GLYPH_SIZE = 96;

export interface CellGlyph {
  // White background and black foreground, in a fixed square. Null is a blank
  // or an unresolved cell, depending on whether it is uncertain.
  pixels: Uint8ClampedArray | null;
  uncertain: boolean;
}

interface Component {
  pixels: number[];
  left: number;
  top: number;
  right: number;
  bottom: number;
}

interface Bounds {
  left: number;
  right: number;
  top: number;
  bottom: number;
}

// Find internal grid lines near their expected positions after rectification.
// Weak or broken lines fall back to even spacing.
export function gridLines(mask: Uint8Array, size: number, horizontal: boolean): number[] {
  const step = (size - 1) / 9;
  const margin = Math.round(size * 0.05);
  const lines = [0];

  for (let line = 1; line < 9; line++) {
    const expected = Math.round(line * step);
    const radius = Math.round(step * 0.16);
    let best = expected;
    let bestCount = 0;
    for (let position = expected - radius; position <= expected + radius; position++) {
      let count = 0;
      for (let along = margin; along < size - margin; along++) {
        const index = horizontal ? position * size + along : along * size + position;
        if (mask[index] > 0) count++;
      }
      if (count > bestCount || (count === bestCount && Math.abs(position - expected) < Math.abs(best - expected))) {
        best = position;
        bestCount = count;
      }
    }
    lines.push(bestCount >= (size - 2 * margin) * 0.33 ? best : expected);
  }

  lines.push(size - 1);
  return lines;
}

function connectedComponents(pixels: Uint8Array, width: number, height: number): Component[] {
  const visited = new Uint8Array(pixels.length);
  const components: Component[] = [];

  for (let start = 0; start < pixels.length; start++) {
    if (!pixels[start] || visited[start]) continue;

    const component: Component = { pixels: [start], left: width, top: height, right: 0, bottom: 0 };
    visited[start] = 1;
    for (let cursor = 0; cursor < component.pixels.length; cursor++) {
      const index = component.pixels[cursor];
      const x = index % width;
      const y = Math.floor(index / width);
      component.left = Math.min(component.left, x);
      component.right = Math.max(component.right, x);
      component.top = Math.min(component.top, y);
      component.bottom = Math.max(component.bottom, y);

      for (let dy = -1; dy <= 1; dy++) {
        for (let dx = -1; dx <= 1; dx++) {
          const nx = x + dx;
          const ny = y + dy;
          if (nx < 0 || nx >= width || ny < 0 || ny >= height) continue;
          const next = ny * width + nx;
          if (!pixels[next] || visited[next]) continue;
          visited[next] = 1;
          component.pixels.push(next);
        }
      }
    }
    components.push(component);
  }
  return components;
}

function normalizeGlyph(component: Component, width: number, height: number): Uint8ClampedArray {
  const source = new Uint8Array(width * height);
  for (const index of component.pixels) source[index] = 1;
  const glyphWidth = component.right - component.left + 1;
  const glyphHeight = component.bottom - component.top + 1;
  const scale = 64 / Math.max(glyphWidth, glyphHeight);
  const outWidth = Math.max(1, Math.round(glyphWidth * scale));
  const outHeight = Math.max(1, Math.round(glyphHeight * scale));
  const left = Math.floor((GLYPH_SIZE - outWidth) / 2);
  const top = Math.floor((GLYPH_SIZE - outHeight) / 2);
  const output = new Uint8ClampedArray(GLYPH_SIZE * GLYPH_SIZE).fill(255);

  for (let y = 0; y < outHeight; y++) {
    for (let x = 0; x < outWidth; x++) {
      const sx = component.left + Math.min(glyphWidth - 1, Math.floor(x / scale));
      const sy = component.top + Math.min(glyphHeight - 1, Math.floor(y / scale));
      if (source[sy * width + sx]) output[(top + y) * GLYPH_SIZE + left + x] = 0;
    }
  }
  return output;
}

export function extractGlyph(mask: Uint8Array, size: number, bounds: Bounds): CellGlyph {
  const marginX = Math.max(3, Math.round((bounds.right - bounds.left) * 0.10));
  const marginY = Math.max(3, Math.round((bounds.bottom - bounds.top) * 0.10));
  const left = bounds.left + marginX;
  const top = bounds.top + marginY;
  const width = bounds.right - marginX - left + 1;
  const height = bounds.bottom - marginY - top + 1;
  const pixels = new Uint8Array(width * height);

  for (let y = 0; y < height; y++) {
    for (let x = 0; x < width; x++) pixels[y * width + x] = mask[(top + y) * size + left + x] > 0 ? 1 : 0;
  }

  const components = connectedComponents(pixels, width, height).filter((component) => {
    const w = component.right - component.left + 1;
    const h = component.bottom - component.top + 1;
    const touchesEdge = component.left === 0 || component.top === 0 || component.right === width - 1 || component.bottom === height - 1;
    // Long, thin lines left at the crop boundary are pieces of the grid.
    return !(touchesEdge && (w > width * 0.65 || h > height * 0.85));
  });

  const candidates = components.filter((component) => {
    const h = component.bottom - component.top + 1;
    return h >= height * 0.26 && component.pixels.length >= width * height * 0.009;
  }).sort((a, b) => b.pixels.length - a.pixels.length);

  if (candidates.length === 0) {
    const suspiciousInk = components.some((component) => component.pixels.length >= width * height * 0.015);
    return { pixels: null, uncertain: suspiciousInk };
  }

  const largest = candidates[0];
  const uncertain = candidates.length > 1 && candidates[1].pixels.length >= largest.pixels.length * 0.4;
  return { pixels: normalizeGlyph(largest, width, height), uncertain };
}

export function extractGridGlyphs(mask: Uint8Array, size: number): CellGlyph[] {
  const x = gridLines(mask, size, false);
  const y = gridLines(mask, size, true);

  return Array.from({ length: 81 }, (_, index) => {
    const row = Math.floor(index / 9);
    const col = index % 9;
    return extractGlyph(mask, size, { left: x[col], right: x[col + 1], top: y[row], bottom: y[row + 1] });
  });
}
