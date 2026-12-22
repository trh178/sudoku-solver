"""Train the small printed-digit model on the Wicht v2 training split.

This is an offline development tool. The browser does not require Python.
Install opencv-python-headless, scikit-learn and Pillow in an isolated venv.
Use only v2_train.tar.bz2, never the project's held-out photo fixtures.
"""

import argparse
import base64
import csv
import hashlib
import io
import json
import tarfile
from pathlib import Path

import cv2
import numpy as np
from PIL import Image
from sklearn.model_selection import GroupShuffleSplit
from sklearn.neural_network import MLPClassifier

SIZE = 720
GLYPH_SIZE = 96
FEATURE_SIZE = 24


def lines(mask, horizontal):
    """Replicate the grid-line refinement in src/scan/cells.ts."""
    margin = round(SIZE * 0.05)
    step = (SIZE - 1) / 9
    projection = np.count_nonzero(mask[:, margin:-margin], axis=1) if horizontal else np.count_nonzero(mask[margin:-margin, :], axis=0)
    result = [0]
    for index in range(1, 9):
        expected = round(index * step)
        radius = round(step * 0.16)
        best = max(range(expected - radius, expected + radius + 1), key=lambda p: (projection[p], -abs(p - expected)))
        result.append(best if projection[best] >= (SIZE - 2 * margin) * 0.33 else expected)
    return result + [SIZE - 1]


def glyph(mask, left, top, right, bottom):
    """Use the same crop margins and connected-component rules as the SPA."""
    mx = max(3, round((right - left) * 0.10))
    my = max(3, round((bottom - top) * 0.10))
    cell = mask[top + my:bottom - my + 1, left + mx:right - mx + 1]
    height, width = cell.shape
    count, labels, stats, _ = cv2.connectedComponentsWithStats(cell, connectivity=8)
    candidates = []
    for index in range(1, count):
        x, y, w, h, area = stats[index]
        touches_edge = x == 0 or y == 0 or x + w == width or y + h == height
        if touches_edge and (w > width * 0.65 or h > height * 0.85):
            continue
        if h >= height * 0.26 and area >= width * height * 0.009:
            candidates.append((area, index, x, y, w, h))
    if not candidates:
        return None
    _, index, x, y, w, h = max(candidates)
    cropped = (labels[y:y + h, x:x + w] == index).astype(np.float32)
    scale = 64 / max(w, h)
    nw, nh = max(1, round(w * scale)), max(1, round(h * scale))
    # Match the browser's nearest-neighbour sampling of the component.
    xs = np.minimum(w - 1, np.floor(np.arange(nw) / scale).astype(int))
    ys = np.minimum(h - 1, np.floor(np.arange(nh) / scale).astype(int))
    patch = np.zeros((GLYPH_SIZE, GLYPH_SIZE), dtype=np.float32)
    px, py = (GLYPH_SIZE - nw) // 2, (GLYPH_SIZE - nh) // 2
    patch[py:py + nh, px:px + nw] = cropped[ys[:, None], xs[None, :]]
    return patch


def board_mask(image, corners):
    original_width, original_height = image.size
    image.thumbnail((1200, 1200), Image.Resampling.LANCZOS)
    source = np.float32([(x * (image.width - 1) / original_width, y * (image.height - 1) / original_height) for x, y in corners])
    destination = np.float32([(0, 0), (SIZE - 1, 0), (SIZE - 1, SIZE - 1), (0, SIZE - 1)])
    transform = cv2.getPerspectiveTransform(source, destination)
    board = cv2.warpPerspective(np.asarray(image.convert("RGB")), transform, (SIZE, SIZE), borderMode=cv2.BORDER_REPLICATE)
    gray = cv2.cvtColor(board, cv2.COLOR_RGB2GRAY)
    gray = cv2.GaussianBlur(gray, (3, 3), 0)
    return cv2.adaptiveThreshold(gray, 255, cv2.ADAPTIVE_THRESH_GAUSSIAN_C, cv2.THRESH_BINARY_INV, 51, 7)


def load_glyphs(archive, outlines):
    with outlines.open(newline="", encoding="utf-8") as stream:
        annotations = {Path(row["filepath"]).name: row for row in csv.DictReader(stream)}

    samples, labels, groups = [], [], []
    # Read the compressed archive sequentially; seeking repeatedly through bzip2
    # is expensive. The archive is small enough to keep its compressed JPEGs in memory.
    with tarfile.open(archive, "r|*") as dataset:
        files = {member.name: dataset.extractfile(member).read() for member in dataset
                 if member.isfile() and member.name.endswith((".jpg", ".dat"))}
    for name in sorted(n for n in files if n.endswith(".jpg")):
        filename = Path(name).name
        row = annotations.get(filename)
        if row is None:
            continue
        image = Image.open(io.BytesIO(files[name]))
        # Several old camera EXIF values rotate an already-upright photo.
        # Exclude any non-upright orientation from training to avoid incorrect labels.
        if image.getexif().get(274, 1) != 1:
            continue
        label = files[name.replace(".jpg", ".dat")].decode(errors="replace").splitlines()
        puzzle = "".join("".join(label[2:]).split())
        if len(puzzle) != 81 or not puzzle.isascii() or not puzzle.isdigit():
            continue
        corners = [(float(row[f"p{i}_x"]), float(row[f"p{i}_y"])) for i in range(1, 5)]
        if any(x < 0 or y < 0 or x > image.width or y > image.height for x, y in corners):
            continue
        mask = board_mask(image, corners)
        xs, ys = lines(mask, False), lines(mask, True)
        for index, digit in enumerate(puzzle):
            if digit == "0":
                continue
            r, c = divmod(index, 9)
            patch = glyph(mask, xs[c], ys[r], xs[c + 1], ys[r + 1])
            if patch is not None:
                samples.append(patch)
                labels.append(int(digit))
                groups.append(filename)
    return np.asarray(samples), np.asarray(labels), np.asarray(groups)


def features(patches):
    block = GLYPH_SIZE // FEATURE_SIZE
    return patches.reshape(-1, FEATURE_SIZE, block, FEATURE_SIZE, block).mean(axis=(2, 4)).reshape(-1, FEATURE_SIZE ** 2)


def augment(patches, labels):
    rng = np.random.default_rng(2026)
    images, targets = [patches], [labels]
    for _ in range(3):
        varied = []
        for patch in patches:
            transform = cv2.getRotationMatrix2D((GLYPH_SIZE / 2, GLYPH_SIZE / 2), rng.uniform(-9, 9), rng.uniform(0.93, 1.07))
            transform[:, 2] += rng.uniform(-3, 3, size=2)
            transformed = cv2.warpAffine(patch, transform, (GLYPH_SIZE, GLYPH_SIZE), flags=cv2.INTER_LINEAR)
            if rng.random() < 0.25:
                transformed = cv2.dilate(transformed, np.ones((2, 2), np.uint8))
            varied.append(transformed)
        images.append(np.asarray(varied))
        targets.append(labels)
    return features(np.concatenate(images)), np.concatenate(targets)


def encode(array):
    return base64.b64encode(np.asarray(array, dtype="<f4").tobytes()).decode("ascii")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--archive", required=True, type=Path)
    parser.add_argument("--outlines", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    args = parser.parse_args()
    patches, labels, groups = load_glyphs(args.archive, args.outlines)
    print(f"Extracted {len(labels)} digits from {len(set(groups))} training photographs.", flush=True)

    train, validation = next(GroupShuffleSplit(n_splits=1, test_size=0.15, random_state=2026).split(patches, labels, groups))
    x_train, y_train = augment(patches[train], labels[train])
    model = MLPClassifier(hidden_layer_sizes=(64, 32), activation="relu", batch_size=128, max_iter=90, random_state=2026, early_stopping=True, n_iter_no_change=12)
    model.fit(x_train, y_train)
    print(f"Photo-held-out training validation accuracy: {model.score(features(patches[validation]), labels[validation]):.1%}", flush=True)
    # The final model uses all training photos, but never the v2 test split.
    x_all, y_all = augment(patches, labels)
    model = MLPClassifier(hidden_layer_sizes=(64, 32), activation="relu", batch_size=128, max_iter=max(20, model.n_iter_), random_state=2026)
    model.fit(x_all, y_all)
    output = {
        "source": "Wicht/Hennebert Sudoku Dataset v2 training split, CC BY 4.0",
        "archiveSha256": hashlib.sha256(args.archive.read_bytes()).hexdigest(),
        "trainingPhotographs": len(set(groups)),
        "trainingDigits": int(len(labels)),
        "featureSize": FEATURE_SIZE,
        "classes": "".join(str(label) for label in model.classes_),
        "layers": [
            {"inputs": int(weights.shape[0]), "outputs": int(weights.shape[1]), "weights": encode(weights), "biases": encode(biases)}
            for weights, biases in zip(model.coefs_, model.intercepts_)
        ],
    }
    args.output.write_text(json.dumps(output, separators=(",", ":")) + "\n", encoding="utf-8")
    print(f"Wrote {args.output} ({args.output.stat().st_size:,} bytes).", flush=True)


if __name__ == "__main__":
    main()
