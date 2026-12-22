const MAX_DIMENSION = 1200;
export const MAX_PHOTO_BYTES = 25 * 1024 * 1024;

export function drawPhoto(source: CanvasImageSource, width: number, height: number): HTMLCanvasElement {
  if (width <= 0 || height <= 0) throw new Error("The photo has no usable image data.");
  const scale = Math.min(1, MAX_DIMENSION / Math.max(width, height));
  const canvas = document.createElement("canvas");
  canvas.width = Math.max(1, Math.round(width * scale));
  canvas.height = Math.max(1, Math.round(height * scale));
  const context = canvas.getContext("2d");
  if (!context) throw new Error("Image processing is unavailable in this browser.");
  context.fillStyle = "white";
  context.fillRect(0, 0, canvas.width, canvas.height);
  context.drawImage(source, 0, 0, canvas.width, canvas.height);
  return canvas;
}

export async function readPhoto(file: File): Promise<HTMLCanvasElement> {
  if (file.size > MAX_PHOTO_BYTES) throw new Error("Choose a photo smaller than 25 MB.");
  const url = URL.createObjectURL(file);
  try {
    const image = new Image();
    image.src = url;
    await image.decode();
    return drawPhoto(image, image.naturalWidth, image.naturalHeight);
  } catch {
    throw new Error("This photo could not be opened. Try a JPEG, PNG or another supported image.");
  } finally {
    URL.revokeObjectURL(url);
  }
}

export function rotatePhoto(source: HTMLCanvasElement, clockwise: boolean): HTMLCanvasElement {
  const rotated = document.createElement("canvas");
  rotated.width = source.height;
  rotated.height = source.width;
  const context = rotated.getContext("2d");
  if (!context) throw new Error("Image processing is unavailable in this browser.");
  context.translate(rotated.width / 2, rotated.height / 2);
  context.rotate((clockwise ? 1 : -1) * Math.PI / 2);
  context.drawImage(source, -source.width / 2, -source.height / 2);
  return rotated;
}
