# Printed Sudoku recognition benchmark

Run the production browser benchmark from `web`:

```powershell
npm run test:e2e -- --project=desktop --grep 'recognition benchmark'
```

The test uses the 20 held-out photographs described in [README.md](README.md). It first attempts automatic grid detection. When the mean corner error exceeds 4% of the normalized photo dimensions or detection fails, it drags the four handles to the annotated outline. It compares the initial recognized 81-digit line against the labels, then edits all incorrect or uncertain cells using the UI and verifies that the confirmed line exactly matches the label. Read time is measured from the Read puzzle click until the review screen appears, excluding capture, detection and manual alignment. Timings are from local desktop Chromium with the grid-processing engine already loaded, and will vary by hardware.

| Photo | Auto crop | Correct occupied | Correct blanks | Exact | Review actions | Read (ms) |
| --- | --- | ---: | ---: | --- | ---: | ---: |
| image18 | Yes | 28/28 | 53/53 | Yes | 0 | 170 |
| image31 | No | 30/30 | 47/51 | No | 5 | 310 |
| image34 | No | 26/26 | 55/55 | Yes | 0 | 280 |
| image39 | No | 26/26 | 53/55 | No | 4 | 197 |
| image47 | Yes | 26/26 | 55/55 | Yes | 0 | 320 |
| image51 | Yes | 34/34 | 47/47 | Yes | 0 | 310 |
| image83 | Yes | 26/26 | 53/55 | No | 2 | 330 |
| image91 | Yes | 26/26 | 55/55 | Yes | 1 | 303 |
| image117 | Yes | 33/33 | 48/48 | Yes | 0 | 331 |
| image126 | No | 26/26 | 53/55 | No | 3 | 303 |
| image148 | Yes | 26/26 | 55/55 | Yes | 0 | 333 |
| image166 | Yes | 30/30 | 51/51 | Yes | 0 | 304 |
| image176 | Yes | 34/34 | 47/47 | Yes | 0 | 256 |
| image193 | Yes | 26/26 | 55/55 | Yes | 0 | 256 |
| image208 | Yes | 32/32 | 49/49 | Yes | 0 | 275 |
| image211 | Yes | 25/25 | 56/56 | Yes | 0 | 271 |
| image1009 | No | 28/28 | 52/53 | No | 1 | 227 |
| image1024 | Yes | 24/24 | 56/57 | No | 3 | 221 |
| image1072 | Yes | 36/36 | 44/45 | No | 1 | 234 |
| image1080 | Yes | 29/29 | 52/52 | Yes | 0 | 240 |
| **Total** | **15/20** | **571/571 (100%)** | **1036/1049 (98.8%)** | **13/20** | **20** | **5471** |

All 20 puzzles were confirmed exactly. The remaining initial errors were extra recognized digits in blank cells. Review actions include correcting these errors and confirming flagged cells, including some with correct predictions. The browser benchmark enforces at least 95% occupied-digit and blank-cell accuracy and exact confirmation for every photo.

## Recognition approach

The initial Tesseract.js single-character prototype achieved 481/571 occupied digits (84.2%), 1049/1049 blanks (100%), 3/20 exact grids and 142 review actions. Mean read time was 2.43 seconds. The printed-digit classifier reached a mean of 0.27 seconds on the same machine and corpus, with much lower review effort. The shipped model therefore uses a small two-hidden-layer neural network with 24×24 pooled glyph inputs and nine digit classes. Runtime inference is plain TypeScript.

The model is trained using the independent v2 training split of the Wicht/Hennebert dataset (152 usable training photos, 4,426 original digit samples, augmented with rotation, scaling, translation and stroke variation). A photo-grouped training validation split achieved 99.7% digit accuracy before the final model was trained on the entire training split. The 160-image training archive and 40-image test archive have no overlapping filenames, and all 20 fixtures are in the test archive. The JSON model includes its training archive SHA-256 and sample counts.

To regenerate it, obtain `v2_train.tar.bz2` and the grid-outline CSV from the [Sudoku Dataset repository](https://github.com/wichtounet/sudoku_dataset) (save the CSV as `outlines.csv`) and run the offline [training script](../../../tools/train_digit_model.py) with Python, OpenCV, scikit-learn and Pillow installed in a virtual environment. From `web`, use:

```powershell
python tools/train_digit_model.py --archive path/to/v2_train.tar.bz2 --outlines path/to/outlines.csv --output src/scan/digit-model.json
```

No training data or Python runtime is required by the deployed app. See the [model attribution](../../../public/recognition-notices.txt) for the dataset license. Physical-phone accuracy, camera behavior and first-load speed remain to be checked on iOS Safari and Android Chrome during HTTPS release testing.
