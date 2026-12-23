import { expect, test } from "@playwright/test";
import type { Page } from "@playwright/test";
import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import type { Corners } from "../../src/scan/geometry";

interface PhotoFixture {
  file: string;
  puzzle: string;
  camera: string;
  corners: Corners;
}

const fixtures = JSON.parse(readFileSync(new URL("../fixtures/photos/labels.json", import.meta.url), "utf8")) as PhotoFixture[];
const scanButton = (page: Page) => page.getByRole("button", { name: "Scan puzzle", exact: true });
const cell = (page: Page, index: number) => page.getByRole("gridcell").nth(index);

function displayedLine(page: Page): Promise<string> {
  return page.getByRole("gridcell").evaluateAll((elements) => elements.map((element) => element.getAttribute("data-digit")).join(""));
}

async function selectPhoto(page: Page, fixture: PhotoFixture): Promise<void> {
  await scanButton(page).click();
  await page.locator("#scan-file-input").setInputFiles(fileURLToPath(new URL(`../fixtures/photos/${fixture.file}`, import.meta.url)));
  await expect(page.getByRole("button", { name: "Read puzzle", exact: true })).toBeEnabled({ timeout: 60_000 });
}

async function alignCorners(page: Page, corners: Corners): Promise<void> {
  for (const [index, corner] of corners.entries()) {
    const handle = page.locator(`[data-corner="${index}"]`);
    const from = (await handle.boundingBox())!;
    const crop = (await page.locator("#scan-crop-view").boundingBox())!;
    await page.mouse.move(from.x + from.width / 2, from.y + from.height / 2);
    await page.mouse.down();
    await page.mouse.move(crop.x + crop.width * corner.x, crop.y + crop.height * corner.y, { steps: 4 });
    await page.mouse.up();
  }
}

async function readPuzzle(page: Page): Promise<void> {
  await page.getByRole("button", { name: "Read puzzle", exact: true }).click();
  await expect(page.getByRole("heading", { name: "Review scan", exact: true })).toBeVisible({ timeout: 90_000 });
}

async function reviewPuzzle(page: Page, expected: string): Promise<number> {
  const actual = await displayedLine(page);
  const flagged = await page.getByRole("gridcell").evaluateAll((elements) =>
    elements.map((element, index) => element.classList.contains("needs-review") ? index : -1).filter((index) => index >= 0));
  const corrections = new Set([...flagged, ...Array.from({ length: 81 }, (_, index) => actual[index] !== expected[index] ? index : -1).filter((index) => index >= 0)]);

  for (const index of corrections) {
    await cell(page, index).click();
    const digit = expected[index];
    await page.getByRole("button", { name: digit === "0" ? "Erase selected cell" : digit, exact: true }).click();
  }
  await expect.poll(() => displayedLine(page)).toBe(expected);
  await expect(page.getByRole("button", { name: "Confirm puzzle" })).toBeEnabled();
  await page.getByRole("button", { name: "Confirm puzzle" }).click();
  await expect(page.getByRole("button", { name: "Solve puzzle" })).toBeEnabled();
  await expect(page.getByRole("button", { name: "Get hint" })).toBeEnabled();
  return corrections.size;
}

test("photo scan must be reviewed and confirmed before solving", async ({ page }) => {
  test.setTimeout(120_000);
  await page.goto("/");
  const fixture = fixtures.find((item) => item.file === "image1009.jpg")!;
  await selectPhoto(page, fixture);
  await readPuzzle(page);
  await expect(page.getByRole("button", { name: "Solve puzzle" })).toBeDisabled();
  await expect(page.getByRole("button", { name: "Get hint" })).toBeDisabled();
  await expect(page.locator("#scan-review-photo")).toBeVisible();
  await page.getByRole("button", { name: "View scanned photo" }).click();
  await expect(page.locator("#scan-full-photo")).toBeVisible();
  await page.locator("#scan-photo-close").click();
  await reviewPuzzle(page, fixture.puzzle);
  await page.getByRole("button", { name: "Get hint" }).click();
  await expect(page.getByRole("status")).toContainText("Hint:");
  const hinted = await displayedLine(page);
  expect([...fixture.puzzle].filter((digit, index) => digit !== hinted[index])).toEqual(["0"]);
  await page.getByRole("button", { name: "Solve puzzle" }).click();
  await expect(page.getByRole("heading", { name: "Solution", exact: true })).toBeVisible();
  await expect(page.locator('.cell[data-digit="0"]')).toHaveCount(0);
});

test("a photo with no detected digits can be retaken without replacing the board", async ({ page }) => {
  await page.goto("/");
  await cell(page, 0).click();
  await page.getByRole("button", { name: "5", exact: true }).click();
  const emptyPhoto = await page.evaluate(() => {
    const canvas = document.createElement("canvas");
    canvas.width = canvas.height = 400;
    const context = canvas.getContext("2d")!;
    context.fillStyle = "white";
    context.fillRect(0, 0, 400, 400);
    return canvas.toDataURL("image/png").split(",")[1];
  });
  await scanButton(page).click();
  await page.locator("#scan-file-input").setInputFiles({ name: "empty.png", mimeType: "image/png", buffer: Buffer.from(emptyPhoto, "base64") });
  await expect(page.getByRole("button", { name: "Read puzzle", exact: true })).toBeEnabled({ timeout: 60_000 });
  await page.getByRole("button", { name: "Read puzzle", exact: true }).click();
  await expect(page.locator("#scan-status")).toContainText("No printed digits were detected");
  await page.getByRole("button", { name: "Choose another photo" }).click();
  await expect(page.getByRole("button", { name: "Choose image" })).toBeVisible();
  await page.getByRole("button", { name: "Close", exact: true }).click();
  await expect(cell(page, 0)).toHaveAttribute("data-digit", "5");
});

test("camera permission denial offers the photo fallback", async ({ page }) => {
  await page.addInitScript(() => {
    Object.defineProperty(navigator, "mediaDevices", {
      configurable: true,
      value: { getUserMedia: async () => { throw new DOMException("Denied", "NotAllowedError"); } },
    });
  });
  await page.goto("/");
  await scanButton(page).click();
  await page.getByRole("button", { name: "Start camera" }).click();
  await expect(page.locator("#scan-status")).toContainText("Camera access was denied or unavailable");
  await expect(page.getByRole("button", { name: "Choose image" })).toBeVisible();
  await expect(page.locator("#scan-native-input")).toHaveAttribute("capture", "environment");
  await page.getByRole("button", { name: "Close", exact: true }).click();
  await expect(page.getByRole("heading", { name: "Enter puzzle" })).toBeVisible();
});

test("canceling the camera releases the video stream and preserves manual input", async ({ page }) => {
  await page.addInitScript(() => {
    const state = { stopped: false, facing: "" };
    Object.defineProperty(window, "cameraTest", { value: state });
    Object.defineProperty(navigator, "mediaDevices", {
      configurable: true,
      value: { getUserMedia: async (constraints: MediaStreamConstraints) => {
        const video = constraints.video as MediaTrackConstraints;
        state.facing = (video.facingMode as ConstrainDOMStringParameters).ideal as string;
        const canvas = document.createElement("canvas");
        canvas.width = 640; canvas.height = 480;
        const stream = canvas.captureStream(10);
        const originalStop = stream.getTracks()[0].stop.bind(stream.getTracks()[0]);
        stream.getTracks()[0].stop = () => { state.stopped = true; originalStop(); };
        return stream;
      } },
    });
  });
  await page.goto("/");
  await cell(page, 0).click();
  await page.getByRole("button", { name: "5", exact: true }).click();
  await scanButton(page).click();
  await page.getByRole("button", { name: "Start camera" }).click();
  await expect(page.locator("#scan-live")).toBeVisible();
  await page.getByRole("button", { name: "Close", exact: true }).click();
  await expect.poll(() => page.evaluate(() => (window as unknown as { cameraTest: { stopped: boolean } }).cameraTest.stopped)).toBe(true);
  expect(await page.evaluate(() => (window as unknown as { cameraTest: { facing: string } }).cameraTest.facing)).toBe("environment");
  await expect(cell(page, 0)).toHaveAttribute("data-digit", "5");
});

test("capturing a live camera frame stops tracks and opens the crop controls", async ({ page }) => {
  test.setTimeout(90_000);
  const fixture = fixtures.find((item) => item.file === "image1009.jpg")!;
  const dataUrl = `data:image/jpeg;base64,${readFileSync(new URL(`../fixtures/photos/${fixture.file}`, import.meta.url)).toString("base64")}`;
  await page.addInitScript((photo) => {
    Object.defineProperty(window, "cameraStopped", { value: false, writable: true });
    Object.defineProperty(navigator, "mediaDevices", {
      configurable: true,
      value: { getUserMedia: async () => {
        const image = new Image();
        image.src = photo;
        await image.decode();
        const canvas = document.createElement("canvas");
        canvas.width = image.naturalWidth; canvas.height = image.naturalHeight;
        const ctx = canvas.getContext("2d")!;
        ctx.drawImage(image, 0, 0);
        const stream = canvas.captureStream(10);
        const timer = setInterval(() => ctx.drawImage(image, 0, 0), 100);
        const track = stream.getTracks()[0];
        const stop = track.stop.bind(track);
        track.stop = () => {
          clearInterval(timer);
          (window as unknown as { cameraStopped: boolean }).cameraStopped = true;
          stop();
        };
        return stream;
      } },
    });
  }, dataUrl);
  await page.goto("/");
  await scanButton(page).click();
  await page.getByRole("button", { name: "Start camera" }).click();
  await expect(page.getByRole("button", { name: "Capture photo" })).toBeEnabled({ timeout: 10_000 });
  const preview = (await page.locator("#scan-video").boundingBox())!;
  const guide = (await page.locator(".camera-guide").boundingBox())!;
  expect(guide.width).toBeCloseTo(guide.height, 0);
  expect(guide.width).toBeLessThan(preview.width);
  expect(guide.height).toBeLessThan(preview.height);
  await page.getByRole("button", { name: "Capture photo" }).click();
  await expect(page.getByRole("button", { name: "Read puzzle", exact: true })).toBeEnabled({ timeout: 60_000 });
  expect(await page.evaluate(() => (window as unknown as { cameraStopped: boolean }).cameraStopped)).toBe(true);
  await expect(page.getByRole("button", { name: "Top left corner" })).toBeVisible();
  await page.getByRole("button", { name: "Close", exact: true }).click();
});

test("invalid image and manual corner controls have a recovery path", async ({ page }) => {
  await page.goto("/");
  await scanButton(page).click();
  await page.locator("#scan-file-input").setInputFiles({ name: "bad.jpg", mimeType: "image/jpeg", buffer: Buffer.from("not an image") });
  await expect(page.locator("#scan-status")).toContainText("could not be opened");
  await expect(page.getByRole("button", { name: "Choose image" })).toBeVisible();
  await page.getByRole("button", { name: "Close", exact: true }).click();

  await selectPhoto(page, fixtures[0]);
  const corner = page.getByRole("button", { name: "Top left corner" });
  const before = await page.locator("#scan-polygon").getAttribute("points");
  await corner.focus();
  await page.keyboard.press("ArrowRight");
  expect(await page.locator("#scan-polygon").getAttribute("points")).not.toBe(before);
  await page.getByRole("button", { name: "Rotate right" }).click();
  await expect(page.getByRole("button", { name: "Read puzzle", exact: true })).toBeEnabled({ timeout: 60_000 });
  await page.getByRole("button", { name: "Rotate left" }).click();
  await expect(page.getByRole("button", { name: "Read puzzle", exact: true })).toBeEnabled({ timeout: 60_000 });
  await page.getByRole("button", { name: "Choose another photo" }).click();
  await expect(page.getByRole("button", { name: "Choose image" })).toBeVisible();
});

test("recognition benchmark on twenty labeled real photos", async ({ page }, testInfo) => {
  test.skip(testInfo.project.name !== "desktop", "Run the photo corpus once on desktop.");
  test.setTimeout(480_000);
  await page.setViewportSize({ width: 1400, height: 1500 });
  await page.goto("/");

  const results: { file: string; automatic: boolean; occupied: number; correctDigits: number; blank: number; correctBlank: number; exact: boolean; uncertain: number; corrections: number; milliseconds: number }[] = [];
  for (const fixture of fixtures) {
    await selectPhoto(page, fixture);
    const detected = await page.locator("#scan-polygon").getAttribute("points");
    const actualCorners = detected!.split(" ").map((point) => point.split(",").map(Number));
    const error = actualCorners.reduce((sum, point, index) => sum + Math.hypot(point[0] / 100 - fixture.corners[index].x, point[1] / 100 - fixture.corners[index].y), 0) / 4;
    const automatic = error < 0.04 && (await page.locator("#scan-status").innerText()).startsWith("Grid detected");
    if (!automatic) await alignCorners(page, fixture.corners);

    const start = Date.now();
    await readPuzzle(page);
    const milliseconds = Date.now() - start;
    const actual = await displayedLine(page);
    const occupied = [...fixture.puzzle].filter((digit) => digit !== "0").length;
    const correctDigits = [...fixture.puzzle].filter((digit, index) => digit !== "0" && digit === actual[index]).length;
    const correctBlank = [...fixture.puzzle].filter((digit, index) => digit === "0" && digit === actual[index]).length;
    const uncertain = await page.locator(".cell.needs-review").count();
    const corrections = await reviewPuzzle(page, fixture.puzzle);
    const result = { file: fixture.file, automatic, occupied, correctDigits, blank: 81 - occupied, correctBlank, exact: actual === fixture.puzzle, uncertain, corrections, milliseconds };
    results.push(result);
    console.log(JSON.stringify(result));
    await page.getByRole("button", { name: "Clear board" }).click();
  }

  expect(results).toHaveLength(20);
  await testInfo.attach("recognition-benchmark.json", { body: JSON.stringify(results, null, 2), contentType: "application/json" });
  const totals = {
    automatic: results.filter((result) => result.automatic).length,
    exact: results.filter((result) => result.exact).length,
    correctDigits: results.reduce((sum, item) => sum + item.correctDigits, 0),
    occupied: results.reduce((sum, item) => sum + item.occupied, 0),
    correctBlank: results.reduce((sum, item) => sum + item.correctBlank, 0),
    blank: results.reduce((sum, item) => sum + item.blank, 0),
    corrections: results.reduce((sum, item) => sum + item.corrections, 0),
    milliseconds: results.reduce((sum, item) => sum + item.milliseconds, 0),
  };
  console.log("Recognition totals", JSON.stringify(totals));
  expect(totals.correctDigits / totals.occupied).toBeGreaterThanOrEqual(0.95);
  expect(totals.correctBlank / totals.blank).toBeGreaterThanOrEqual(0.95);
});
