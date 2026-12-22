export interface Point {
  x: number;
  y: number;
}

// Corners are normalized to image dimensions, in clockwise order starting
// at the top left. The same coordinates work on screens of any size.
export type Corners = readonly [Point, Point, Point, Point];

export function orderCorners(points: readonly Point[]): Corners {
  if (points.length !== 4) throw new RangeError("A puzzle needs four corners.");

  const centre = points.reduce((sum, point) => ({ x: sum.x + point.x / 4, y: sum.y + point.y / 4 }), { x: 0, y: 0 });
  const clockwise = [...points].sort((a, b) =>
    Math.atan2(a.y - centre.y, a.x - centre.x) - Math.atan2(b.y - centre.y, b.x - centre.x),
  );
  const start = clockwise.reduce((best, point, index) =>
    point.x + point.y < clockwise[best].x + clockwise[best].y ? index : best, 0);
  return [clockwise[start], clockwise[(start + 1) % 4], clockwise[(start + 2) % 4], clockwise[(start + 3) % 4]];
}

export function validCorners(corners: Corners): boolean {
  if (corners.some(({ x, y }) => !Number.isFinite(x) || !Number.isFinite(y) || x < 0 || x > 1 || y < 0 || y > 1)) {
    return false;
  }

  let area = 0;
  for (let index = 0; index < 4; index++) {
    const a = corners[index];
    const b = corners[(index + 1) % 4];
    const c = corners[(index + 2) % 4];
    const cross = (b.x - a.x) * (c.y - b.y) - (b.y - a.y) * (c.x - b.x);
    if (cross <= 0.001 || Math.hypot(b.x - a.x, b.y - a.y) < 0.05) return false;
    area += a.x * b.y - a.y * b.x;
  }

  return area / 2 >= 0.025;
}

export function defaultCorners(width: number, height: number): Corners {
  const side = Math.min(width, height) * 0.85;
  const left = (width - side) / (2 * width);
  const top = (height - side) / (2 * height);
  return [{ x: left, y: top }, { x: 1 - left, y: top }, { x: 1 - left, y: 1 - top }, { x: left, y: 1 - top }];
}

export function moveCorner(corners: Corners, index: number, position: Point): Corners {
  const next: [Point, Point, Point, Point] = [...corners];
  next[index] = { x: Math.max(0, Math.min(1, position.x)), y: Math.max(0, Math.min(1, position.y)) };
  return next;
}
