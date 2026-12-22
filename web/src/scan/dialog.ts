import { defaultCorners, moveCorner, validCorners } from "./geometry";
import type { Corners } from "./geometry";
import { drawPhoto, readPhoto, rotatePhoto } from "./photo";
import { detectGrid } from "./vision";
import { recognizePhoto } from "./recognition";
import type { ScanResult } from "./recognition";

function get<T extends Element>(id: string): T {
  const found = document.getElementById(id);
  if (!found) throw new Error(`Missing scan element: ${id}`);
  return found as unknown as T;
}

function imageData(canvas: HTMLCanvasElement): ImageData {
  const context = canvas.getContext("2d");
  if (!context) throw new Error("Image processing is unavailable in this browser.");
  return context.getImageData(0, 0, canvas.width, canvas.height);
}

export function setupScanDialog(onResult: (result: ScanResult) => void): void {
  const dialog = get<HTMLDialogElement>("scan-dialog");
  const status = get<HTMLElement>("scan-status");
  const sourceStage = get<HTMLElement>("scan-source");
  const liveStage = get<HTMLElement>("scan-live");
  const cropStage = get<HTMLElement>("scan-crop");
  const video = get<HTMLVideoElement>("scan-video");
  const canvas = get<HTMLCanvasElement>("scan-canvas");
  const cropView = get<HTMLElement>("scan-crop-view");
  const polygon = get<SVGPolygonElement>("scan-polygon");
  const handles = Array.from(cropView.querySelectorAll<HTMLButtonElement>(".corner-handle"));
  const startCameraButton = get<HTMLButtonElement>("scan-start-camera");
  const captureButton = get<HTMLButtonElement>("scan-capture");
  const readButton = get<HTMLButtonElement>("scan-read");
  const rotateLeft = get<HTMLButtonElement>("scan-rotate-left");
  const rotateRight = get<HTMLButtonElement>("scan-rotate-right");
  const retakeButton = get<HTMLButtonElement>("scan-retake");
  const fileInput = get<HTMLInputElement>("scan-file-input");
  const nativeInput = get<HTMLInputElement>("scan-native-input");

  let photo: HTMLCanvasElement | null = null;
  let corners: Corners = defaultCorners(1, 1);
  let stream: MediaStream | null = null;
  let operation: AbortController | null = null;
  let busy = false;

  function message(text: string, error = false): void {
    status.textContent = text;
    status.dataset.tone = error ? "error" : "info";
  }

  function stopCamera(): void {
    stream?.getTracks().forEach((track) => track.stop());
    stream = null;
    video.srcObject = null;
    captureButton.disabled = true;
  }

  function cancelOperation(): void {
    operation?.abort();
    operation = null;
  }

  function beginOperation(): AbortController {
    cancelOperation();
    const controller = new AbortController();
    operation = controller;
    return controller;
  }

  function current(controller: AbortController): boolean {
    return dialog.open && operation === controller && !controller.signal.aborted;
  }

  function showStage(stage: "source" | "live" | "crop"): void {
    sourceStage.hidden = stage !== "source";
    liveStage.hidden = stage !== "live";
    cropStage.hidden = stage !== "crop";
    retakeButton.hidden = stage === "source";
  }

  function renderCorners(): void {
    polygon.setAttribute("points", corners.map(({ x, y }) => `${x * 100},${y * 100}`).join(" "));
    polygon.classList.toggle("invalid", !validCorners(corners));
    handles.forEach((handle, index) => {
      handle.style.left = `${corners[index].x * 100}%`;
      handle.style.top = `${corners[index].y * 100}%`;
      handle.disabled = busy;
    });
    readButton.disabled = busy || !validCorners(corners);
    rotateLeft.disabled = rotateRight.disabled = busy;
  }

  function reset(): void {
    stopCamera();
    cancelOperation();
    photo = null;
    canvas.width = canvas.height = 1;
    fileInput.value = nativeInput.value = "";
    busy = false;
    startCameraButton.disabled = false;
    readButton.textContent = "Read puzzle";
    showStage("source");
    message("Capture a photo or choose an image of a printed puzzle.");
  }

  async function showPhoto(next: HTMLCanvasElement): Promise<void> {
    const controller = beginOperation();
    stopCamera();
    photo = next;
    corners = defaultCorners(next.width, next.height);
    canvas.width = next.width;
    canvas.height = next.height;
    const context = canvas.getContext("2d");
    if (!context) throw new Error("Image processing is unavailable in this browser.");
    context.drawImage(next, 0, 0);
    showStage("crop");
    busy = true;
    renderCorners();
    message("Finding the Sudoku grid…");

    try {
      const detected = await detectGrid(imageData(next));
      if (!current(controller)) return;
      if (detected) corners = detected;
      message(detected ? "Grid detected. Adjust the corners if needed." : "Grid not found automatically. Align the four corners manually.");
    } catch {
      if (current(controller)) message("Automatic grid detection was unavailable. Align the corners manually.", true);
    } finally {
      if (current(controller)) {
        busy = false;
        operation = null;
        renderCorners();
      }
    }
  }

  async function selectPhoto(input: HTMLInputElement): Promise<void> {
    const file = input.files?.[0];
    input.value = "";
    if (!file) return;
    const controller = beginOperation();
    stopCamera();
    startCameraButton.disabled = false;
    message("Opening photo…");
    try {
      const next = await readPhoto(file);
      if (current(controller)) await showPhoto(next);
    } catch (error) {
      if (current(controller)) {
        operation = null;
        message(error instanceof Error ? error.message : "Could not open the photo.", true);
      }
    }
  }

  async function startCamera(): Promise<void> {
    const controller = beginOperation();
    stopCamera();
    if (!navigator.mediaDevices?.getUserMedia) {
      message("Live camera access requires HTTPS and a supported browser. Take a photo or choose an image instead.", true);
      return;
    }

    startCameraButton.disabled = true;
    message("Waiting for camera permission…");
    try {
      const acquired = await navigator.mediaDevices.getUserMedia({
        audio: false,
        video: { facingMode: { ideal: "environment" }, width: { ideal: 1280 }, height: { ideal: 960 } },
      });
      if (!current(controller)) {
        acquired.getTracks().forEach((track) => track.stop());
        return;
      }
      stream = acquired;
      video.srcObject = acquired;
      showStage("live");
      await video.play();
      if (!current(controller)) return;
      captureButton.disabled = video.videoWidth === 0;
      message("Position the entire puzzle inside the guide and capture it.");
    } catch {
      if (current(controller)) {
        stopCamera();
        showStage("source");
        startCameraButton.disabled = false;
        message("Camera access was denied or unavailable. Take a photo or choose an image instead.", true);
      }
    }
  }

  async function capture(): Promise<void> {
    if (video.videoWidth === 0 || video.videoHeight === 0) return;
    try {
      const captured = drawPhoto(video, video.videoWidth, video.videoHeight);
      await showPhoto(captured);
    } catch {
      message("Could not capture the photo. Try again or choose an image.", true);
    }
  }

  async function read(): Promise<void> {
    if (!photo || busy || !validCorners(corners)) return;
    const controller = beginOperation();
    busy = true;
    readButton.textContent = "Reading…";
    renderCorners();

    try {
      const result = await recognizePhoto(imageData(photo), corners, (text) => {
        if (current(controller)) message(text);
      }, controller.signal);
      if (!current(controller)) return;
      if (!/[1-9]/.test(result.puzzle) && result.uncertain.length === 0) {
        message("No printed digits were detected. Adjust the grid or choose another photo.", true);
        return;
      }
      dialog.close();
      onResult(result);
    } catch (error) {
      if (current(controller)) message(error instanceof Error ? error.message : "Could not read the puzzle. Try another photo.", true);
    } finally {
      if (current(controller)) {
        operation = null;
        busy = false;
        readButton.textContent = "Read puzzle";
        renderCorners();
      }
    }
  }

  handles.forEach((handle, index) => {
    handle.addEventListener("pointerdown", (event) => {
      if (busy) return;
      handle.setPointerCapture(event.pointerId);
      event.preventDefault();
    });
    handle.addEventListener("pointermove", (event) => {
      if (!handle.hasPointerCapture(event.pointerId)) return;
      const bounds = cropView.getBoundingClientRect();
      corners = moveCorner(corners, index, { x: (event.clientX - bounds.left) / bounds.width, y: (event.clientY - bounds.top) / bounds.height });
      renderCorners();
    });
    handle.addEventListener("keydown", (event) => {
      const directions: Record<string, [number, number]> = { ArrowUp: [0, -1], ArrowDown: [0, 1], ArrowLeft: [-1, 0], ArrowRight: [1, 0] };
      const direction = directions[event.key];
      if (!direction || busy) return;
      event.preventDefault();
      const step = event.shiftKey ? 0.05 : 0.01;
      corners = moveCorner(corners, index, { x: corners[index].x + direction[0] * step, y: corners[index].y + direction[1] * step });
      renderCorners();
    });
  });

  get("scan").addEventListener("click", () => { reset(); dialog.showModal(); });
  get("scan-close").addEventListener("click", () => dialog.close());
  dialog.addEventListener("close", reset);
  window.addEventListener("pagehide", reset);
  retakeButton.addEventListener("click", reset);
  startCameraButton.addEventListener("click", () => { void startCamera(); });
  captureButton.addEventListener("click", () => { void capture(); });
  video.addEventListener("loadedmetadata", () => {
    if (!stream || !video.videoWidth || !video.videoHeight) return;
    const ratio = video.videoWidth / video.videoHeight;
    const cameraView = video.parentElement!;
    cameraView.style.aspectRatio = String(ratio);
    cameraView.style.maxWidth = `min(100%, ${55 * ratio}dvh)`;
    cameraView.style.setProperty("--guide-width", `${Math.min(85, 85 / ratio)}%`);
    captureButton.disabled = false;
  });
  get("scan-file-button").addEventListener("click", () => fileInput.click());
  get("scan-native-button").addEventListener("click", () => nativeInput.click());
  fileInput.addEventListener("change", () => { void selectPhoto(fileInput); });
  nativeInput.addEventListener("change", () => { void selectPhoto(nativeInput); });
  rotateLeft.addEventListener("click", () => { if (photo) void showPhoto(rotatePhoto(photo, false)); });
  rotateRight.addEventListener("click", () => { if (photo) void showPhoto(rotatePhoto(photo, true)); });
  readButton.addEventListener("click", () => { void read(); });
}
