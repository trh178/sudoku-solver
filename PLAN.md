# Sudoku Solver Revival

**Reviewed and approved.** The F# solver, CLI, HTTP API and Lambda package (phases 1 and 2) are merged. Phase 3 (manual-entry browser SPA) is complete and ready for review. Camera recognition and the hosted release follow in phases 4 and 5.

## 1. Goals

- Revive the 2013 Haskell solver as a functional programming project, preserving its human-style approach to solving Sudoku.
- Reuse the algorithms, data model, function structure, puzzle files and input/output conventions wherever practical.
- Make it easy to build, run and debug on a modern Windows computer.
- Expose the solver through an AWS-hosted HTTP API with a deployment optimized for the AWS Free Tier and extremely low-volume personal use.
- Build a mobile-friendly single-page web app that runs in the phone's ordinary browser, photographs a printed Sudoku, turns it into the familiar 81-character input line, and solves it. Opening an HTTPS URL is the entire installation experience.

The first release will support standard 9×9 Sudoku, manual entry, printed puzzle recognition and random selection from the existing puzzle pool.

## 2. What we have today

The original project is small enough to port in its entirety. Its last commit was March 28, 2013 (`c1b8b2f`). The complete historical project is preserved in [`original/`](original/), and the puzzle data is also available in `puzzles/` for the revived project.

| Existing asset | What's worth carrying forward |
| --- | --- |
| [Sudoku.hs](original/Sudoku.hs) | The core data types, candidate elimination, region transformations, solving stages, fallback search, puzzle selection and CLI. |
| [sudoku-test.hs](original/sudoku-test.hs) | The thin command-line entry point. |
| [scotty-service.hs](original/scotty-service.hs) | The `/solve/:puzzle` and `/generate` HTTP service concepts. |
| [puzzles/sample-puzzles](puzzles/sample-puzzles) | Six known inputs, each 81 digits after whitespace normalization. |
| [puzzles/sample-solutions](puzzles/sample-solutions) | Six expected solutions, stored as nine lines of nine digits. |
| [puzzles/puzzle-pool](puzzles/puzzle-pool) | 244 distinct puzzle strings of 81 digits after trimming. The original `generate` function selects from this collection. |
| [Original README.md](original/README.md) | The original motivation and usage. |

The canonical puzzle representation is a string of 81 ASCII digits, ordered left to right and top to bottom, with `0` representing an empty cell. For example, the first sample input is:

```text
000260701680070090190004500820100040004602900050003028009300074040050036703018000
```

This representation should remain the boundary between the CLI, the API and the web app.

## 3. Language choice

**Recommendation: F# on .NET 10 (LTS).** F# is the closest practical match to the structure and style of the existing Haskell code. Its immutable lists, discriminated unions, pattern matching, function composition, currying and recursive functions map naturally to the original implementation. It can also use the standard .NET tooling and AWS Lambda's .NET runtime. [F# language reference](https://learn.microsoft.com/en-us/dotnet/fsharp/language-reference/discriminated-unions) · [.NET support policy](https://dotnet.microsoft.com/en-us/platform/support/policy/dotnet-core) · [AWS Lambda runtimes](https://docs.aws.amazon.com/lambda/latest/dg/lambda-runtimes.html)

An example of how closely the existing data types map:

**Original Haskell**

```haskell
data Cell = Undecided [Int]
          | Decided Int
          deriving (Show, Eq)

type Region = [Cell]
type Board = [Cell]
```

**Illustrative F# equivalent**

```fsharp
type Cell =
    | Undecided of int list
    | Decided of int

type Region = Cell list
type Board = Cell list
```

| Option | Fidelity to Haskell | Local development and AWS |
| --- | --- | --- |
| **F#** | Excellent. Most functions can be ported individually with familiar types and names. | Standard `dotnet` commands, F# Interactive for experimentation, managed .NET Lambda runtime. |
| TypeScript | Good. Discriminated unions, readonly arrays and functional patterns can approximate the design. | Node.js Lambda runtime and one language for backend and web app. More changes to express the Haskell idioms. |
| Python | Moderate. Concise list operations and pattern matching, with less static type enforcement. | Simple local execution and managed Lambda runtime. More changes to preserve the original type model. |

The supported .NET 10 SDK was installed during phase 1. We can run F# snippets with `dotnet fsi`, and build, execute and test projects with `dotnet build`, `dotnet run` and `dotnet test`. [F# Interactive](https://learn.microsoft.com/en-us/dotnet/fsharp/tools/fsharp-interactive)

For the web app, use TypeScript, Vite and ordinary HTML/CSS. This keeps the UI small and gives us access to browser video, image processing and OCR libraries. The same static web build will work in desktop and mobile browsers. Install a normal Node.js distribution with npm when we begin the web phase. A heavier SPA framework is unnecessary for one screen.

## 4. Port the solver in the spirit of the original

The important characteristic of `Sudoku.hs` is the staged application of Sudoku constraints. It reduces candidates systematically before resorting to guesses, much as someone would solve a puzzle by hand.

| Original functions | Porting approach |
| --- | --- |
| `Cell`, `Region`, `Board`, `initBoard`, `populateBoard`, `cellShow` | Keep the decided/undecided distinction, immutable candidate lists and flat, row-major board. |
| `extractRow`, `extractCol`, `extractBox`, `s_transpose`, `s_btransform` | Retain region extraction and the transformations that let rows, columns and boxes share the same sweep logic. |
| `prune`, `sweep` | Eliminate candidates based on decided cells, and decide a cell when there is only one remaining candidate (naked single). |
| `usweep` | Retain the unique-candidate rule (hidden single in a region). |
| `ecsweep`, `ecsweepk` | Preserve combination-based candidate elimination (naked subsets, such as pairs and triples). |
| `checkRows`, `checkCols`, `checkBoxes` and `ecSweep*` | Compose region checks to apply the same rules across the board. |
| `solveBoard`, `findContradiction` | Retain the staged solver and contradiction detection. Use explicit fixed-point iteration over complete sweeps. |
| `guess`, `reduce`, `bruteForce` | Port the fallback idea to bounded recursive backtracking. Apply all logical rules again after each guess. |
| `solve`, `generate` | Preserve their concepts and the original string format. |

### Preserve source and make changes traceable

- Retain a complete snapshot of the original project in `original/`, including its Haskell files, build files, documentation, license and puzzle data. Use the original function names and module structure where practical. The root `puzzles/` directory contains the working copies for the revived project.
- Port small groups of related functions and compare against fixtures before combining them into the full solver. Keep the initial migration free of unrelated optimizations.
- Translate Haskell-specific lazy lists and list operations carefully. For example, an infinite `cycle` needs an F# sequence or an explicit stage loop. Preserve the semantics of candidate list difference and union.
- Keep solver functions pure, with file access, random selection, CLI I/O and HTTP serialization handled at the edges.

### Address correctness gaps during the port

The original code uses `Decided 33` as a contradiction sentinel, treats every decided cell as evidence of completion, and uses a limited guess/reduce fallback. Its input parser also allows a board of fewer than 81 cells. These are opportunities to improve reliability while keeping the original algorithm recognizable.

- Introduce explicit invalid-input, contradiction and solve-result types. Validate length, digit range, and duplicate givens before solving.
- Verify that candidate elimination never destroys a viable solution, including the combination-based sweeps. Treat an empty candidate set or impossible region as a contradiction.
- After a complete round of row, column and box sweeps produces no changes, enable subset elimination. Return to the basic rules after progress. Invoke guessing only when the logical rules reach a fixed point.
- For guesses, initially preserve the original first-undecided-cell and candidate ordering. If a branch fails, restore its original board and try the next candidate. Consider choosing the fewest-candidate cell only if measured performance warrants it.
- Validate completed boards against all 27 regions and the original givens. Limit search work so an unsolvable puzzle cannot tie up an API invocation indefinitely.
- Recommend returning the first valid solution and reporting search exhaustion or a work-limit result explicitly. Detecting multiple solutions is a separate behavior we can decide during review.
- Trim puzzle-pool entries and select uniformly from the actual number of valid lines. This addresses the hard-coded `245` and the possibility of an invalid zero-based line number in the original random selection.

## 5. Architecture

```mermaid
flowchart TD
    Phone[Mobile browser] -->|HTTPS| CDN[Amazon CloudFront Free plan]
    CDN --> Assets[Private S3 bucket: SPA assets]
    subgraph Browser[Inside the browser]
        Camera[Camera or image file] --> OCR[Grid extraction and OCR]
        OCR --> Grid[Editable Sudoku grid]
        Manual[Manual entry or pasted string] --> Grid
    end
    Grid -->|81-digit string via HTTPS| Gateway[API Gateway HTTP API]
    Gateway --> Lambda[On-demand Lambda: F# / .NET]
    Lambda --> Solver[Pure F# solver]
    Lambda --> Pool[Bundled puzzle pool]
    Lambda -->|Logs and metrics| Logs[CloudWatch]
    Gateway -->|Solution or error| Grid
```

The CLI and API use the same solver library. The ASP.NET Core API runs locally with Kestrel and in Lambda with the AWS hosting adapter. Recognition runs on the phone, and the API receives the confirmed digit string. This makes the backend stateless and keeps photos on the user's device.

### API contract

| Method and path | Request | Successful response |
| --- | --- | --- |
| `POST /solve` | `{"puzzle":"<81 digits>"}` | `{"solution":"<81 digits>"}` |
| `GET /generate` | None | `{"puzzle":"<81 digits>"}` |

- `400` for malformed input or inconsistent givens, `413` for requests larger than 2,048 bytes, `415` for an unsupported media type, `422` if there is no solution, and `503` if a bounded solve exhausts its work limit or the puzzle pool is unavailable. Errors return JSON with a stable code and readable message. The API defaults to 1,000 solver work units per solve.
- Consider a small optional compatibility route, `GET /solve/{puzzle}`, matching the original Scotty service. If backward compatibility matters, we can preserve the old JSON string responses too or version the new API routes.
- Expose an optional technique summary later if we want to show whether a solution required hidden singles, subsets or guesses.

### AWS deployment

- Use a managed .NET 10 Lambda behind API Gateway HTTP API. Package the F# assembly and puzzle pool with an ordinary .NET Lambda handler. Confirm the build, packaging and local invocation of an F# handler early. [AWS Lambda .NET tools](https://docs.aws.amazon.com/lambda/latest/dg/csharp-package-cli.html) · [HTTP API Lambda integration](https://docs.aws.amazon.com/apigateway/latest/developerguide/getting-started.html)
- Serve the built SPA from a private S3 Standard bucket through CloudFront with origin access control and HTTPS. Prefer the CloudFront $0/month flat-rate Free plan, subject to account eligibility, with its provided `cloudfront.net` hostname. Configure the API URL and CORS for the deployed web origin. [Secure static website hosting](https://docs.aws.amazon.com/AmazonCloudFront/latest/DeveloperGuide/getting-started-secure-static-website-cloudformation-template.html) · [CloudFront pricing plans](https://aws.amazon.com/cloudfront/pricing/)
- Define repeatable infrastructure in AWS SAM/CloudFormation. Include the Free CloudFront pricing-plan subscription where supported (`AWS::PricingPlanManager::Subscription`), along with its required CloudFront distribution and WAF ACL. Verify the subscription is active before release. Select an AWS account/region and a budget before deployment. [CloudFormation pricing-plan subscription](https://docs.aws.amazon.com/AWSCloudFormation/latest/TemplateReference/aws-resource-pricingplanmanager-subscription.html)
- Begin with a local HTTP adapter over the same application functions and contracts, so the UI can be developed without an AWS account. Provide one documented development command for each part and smoke-test the deployed endpoints against a known puzzle.

### Free Tier and estimated monthly cost

The deployment is intended for occasional personal use. A conservative planning assumption is 1,000 API calls per month (including generation and any retries), 512 MB Lambda memory and one second of average billed execution time. Even this is likely higher than our normal usage. Assume up to 100 MB of static assets and 100 fresh loads of a 20 MB web bundle, or about 2 GB of monthly transfer. The final estimates should use measured build size and Lambda duration.

| Service | Published free allowance / pricing | Example monthly usage and estimate |
| --- | --- | --- |
| [Lambda](https://aws.amazon.com/lambda/pricing/) | Recurring 1 million requests and 400,000 GB-seconds per month. | 1,000 invocations × 0.5 GB × 1s = 500 GB-seconds, well within the allowance. $0 if available. |
| [API Gateway HTTP API](https://aws.amazon.com/api-gateway/pricing/) | Introductory offer of 1 million HTTP API requests/month for up to 12 months for eligible accounts. AWS also offers eligible new accounts credits. Standard example rate is $1/million calls. | 1,000 small requests cost approximately $0.001 before applicable offers. Any data transfer charges would be negligible at this volume. |
| [CloudFront Free plan](https://aws.amazon.com/cloudfront/pricing/) | $0/month, 1 million requests, 100 GB of monthly data transfer and 5 GB of S3 Standard storage credits. | About 2 GB transfer and well under the request allowance. $0 for the distribution. |
| [S3 Standard](https://aws.amazon.com/s3/pricing/) | Storage and object operations are usage-based, with applicable credits (including CloudFront storage credits). | Approximately 100 MB of assets plus deployment packages. Object reads and uploads could cost fractions of a cent to a few cents. Retain only the necessary deployment artifacts. |
| [CloudWatch](https://aws.amazon.com/cloudwatch/pricing/) | Monthly free usage includes 5 GB of log data. | A few MB of ordinary logs, with short retention. $0 if available. |

**Expected operating cost is $0 where the applicable allowances and credits cover all usage.** With the same light usage after introductory offers expire, estimate a few cents per month, comfortably below $1/month under the stated assumptions. This is an illustrative estimate, not a bill prediction. Confirm region-specific prices, the account's eligibility and remaining shared free allowances before deployment. The AWS account Free Plan and introductory credits are time-limited for new customers, so the architecture should also be inexpensive for a long-lived paid account. [AWS Free Tier account plans](https://docs.aws.amazon.com/awsaccountbilling/latest/aboutv2/free-tier-plans.html)

#### Deployment settings for personal use

- Use one AWS region and one production stack. Keep other development and testing local.
- Start Lambda at 512 MB, a 5-second timeout, and reserved concurrency of 1 or 2. Benchmark and adjust if needed. Use on-demand invocation with zero provisioned concurrency.
- Configure API Gateway HTTP API route/stage throttling at around 1 request/second with a burst of 3. Handle `429` gracefully in the SPA. Limit accepted input to a small JSON request containing the puzzle and cap work inside the solver.
- Use standard AWS-provided HTTPS hostnames and the included TLS on CloudFront. Avoid domain registration, EC2 instances, NAT gateways, load balancers, paid caching, databases and paid OCR services for the initial release.
- Keep recognition entirely in the browser, cache static OCR model assets, and make API calls only when the user explicitly requests a solve or random puzzle.
- Keep CloudWatch logs concise with 7-day retention. Use standard metrics and avoid paid detailed metrics, tracing and recurring synthetic health checks. Remove stale deployment packages and unused static assets.
- Enable budget and Free Tier usage alerts before deployment (for example, an alert on any actual spend and another at $1/month). Document a way to pause solver invocations and remove the stack if necessary. Budget alerts can lag, and HTTP API throttles are best-effort. Even the $0 CloudFront plan covers only its included resources, so there is no guaranteed account-wide $0 cap. [AWS Budgets](https://docs.aws.amazon.com/cost-management/latest/userguide/budgets-managing-costs.html) · [HTTP API throttling](https://docs.aws.amazon.com/apigateway/latest/developerguide/http-api-throttling.html)

## 6. Mobile web app

The initial app should have a single responsive screen with a traditional Sudoku grid, prominent 3×3 box borders, large touch targets and a compact 1–9 keypad. Clues and solved cells should be visually distinguishable. The delivery target is a normal website opened in iOS Safari or Android Chrome. No native app project, mobile distribution process, store submission or installation is required.

Browser-based camera capture is supported. The web camera API `navigator.mediaDevices.getUserMedia()` can request the phone's rear camera while the page is open, with user permission and an HTTPS origin. HTML file input with `capture="environment"` also allows supported mobile browsers to offer the rear camera using the device's photo interface. The [Xago scanning workflow](https://playxago.com/scan) is the user's reference for how this experience should feel. Camera availability and permissions vary, and we will test the actual flow in mobile browsers. [MDN camera access](https://developer.mozilla.org/en-US/docs/Web/API/MediaDevices/getUserMedia) · [MDN capture attribute](https://developer.mozilla.org/en-US/docs/Web/HTML/Reference/Attributes/capture)

The user flow consists of five steps.

1. Tap **Scan puzzle**, **Enter puzzle**, or **Random puzzle**.
2. For scanning, take a photo of the physical puzzle or select an existing image. For manual entry, tap cells or paste the 81-digit line.
3. Review the editable grid. Highlight uncertain OCR cells and conflicting clues. Allow any recognized digit to be corrected or cleared.
4. Tap **Solve** to send the confirmed 81-digit input to the API.
5. Show the result in the same grid and allow copying the input and solution lines, clearing the board, or trying another puzzle.

The phase 3 SPA implements the manual-entry portion with a responsive 9×9 grid, touch keypad, keyboard navigation, 81-digit paste, duplicate-clue highlighting, random puzzles, solving and separate copy actions for the original input and solution. The browser uses the F# HTTP API through Vite's local proxy in development, or a configured HTTPS API URL in the production build. Editing or clearing the board cancels pending requests so an outdated response cannot replace the user's changes.

### Camera and image recognition

Start with a small prototype using real phone photographs. The recognition pipeline is the largest uncertainty in the project.

1. Capture a still image in the browser. Start with a rear-facing live `getUserMedia` preview, a square framing guide and a capture button. Stop camera tracks on capture or exit. Provide a browser photo input (`accept="image/*" capture="environment"`) and image-file selection as fallbacks if live camera access is denied or unavailable. Use a trusted HTTPS development URL for phone testing, since an ordinary HTTP LAN address will not provide live camera access. [Camera capture attribute](https://developer.mozilla.org/en-US/docs/Web/HTML/Reference/Attributes/capture) · [getUserMedia](https://developer.mozilla.org/en-US/docs/Web/API/MediaDevices/getUserMedia)
2. Normalize orientation, downsample large photos, detect the grid's four outer corners, and apply a perspective transform to straighten the board. Provide an adjustable four-corner crop if automatic detection fails. Evaluate OpenCV.js for these operations. [OpenCV.js transformations](https://docs.opencv.org/4.x/dd/d52/tutorial_js_geometric_transformations.html)
3. Divide the corrected grid into 81 cells and crop out the borders. Identify genuinely blank cells using image analysis, then recognize the digits in the occupied cells.
4. Evaluate Tesseract.js with a single-character configuration and a `1–9` whitelist. Use a shared worker for the image so initialization is performed once. Its speed and accuracy on Sudoku cells need to be measured on actual phones. Consider a small digit classifier if the OCR prototype is inadequate. [Tesseract.js API](https://github.com/naptha/tesseract.js/blob/master/docs/api.md)
5. Convert cells in row-major order. Blank cells become `0`; uncertain occupied cells remain flagged until the user confirms a digit or marks them empty. Show the result beside the original image when reviewing corrections. Only then serialize and submit the puzzle.

The initial recognition target is clean, printed Sudoku in books, newspapers and on screens, including moderate skew and imperfect lighting. Handwritten digits, tiny pencil marks and unusual grid layouts can be evaluated after the printed-puzzle workflow is reliable.

## 7. Repository layout

```text
original/                                    complete 2013 Haskell project snapshot
  Sudoku.hs, sudoku-test.hs, scotty-service.hs
  Setup.hs, sudoku.cabal, Procfile
  README.md, LICENSE, .gitignore
  puzzles/                                   preserved original data
puzzles/                                     working fixtures and puzzle pool
src/
  Sudoku.Core/                               F# solver and validation
  Sudoku.Cli/                                command-line entry point
  Sudoku.Api/                                Lambda handler and local HTTP adapter
tests/
  Sudoku.Tests/                              solver and API regression tests
web/                                         mobile SPA and recognition pipeline
infra/                                       AWS SAM/CloudFormation template
PLAN.md                                      this plan
README.md                                    revived project overview
LICENSE                                      original project license
```

## 8. Implementation milestones

| Phase | Deliverable | Done when |
| --- | --- | --- |
| 0. Review and setup | Agreed plan and toolchain | Language and release scope agreed. Supported SDK installed. |
| 1. Core port and CLI | A functioning F# port with local CLI | All six sample solutions match exactly after normalization. All 244 pool puzzles are solved and independently checked for valid rows, columns, boxes and preservation of givens. Regression cases cover validation, contradictions, logical sweeps and fallback search. |
| 2. API | Local HTTP interface and deployable Lambda package | Solve and generate endpoints work against known inputs and error cases. Package invocation works in a Lambda-compatible test environment. |
| 3. Manual-entry SPA | Complete mobile UI with API integration | Enter, paste, solve, generate and correct puzzles without camera access. Tested at a phone-sized viewport. |
| 4. Camera recognition | Browser-based grid extraction and OCR | A representative set of at least 20 labeled printed-puzzle photos has recorded occupied-cell digit accuracy, blank-cell accuracy, exact-grid recognition rate, recognition time and correction effort. Aim for 95%+ accuracy on both occupied and blank cells in clean photos and a correct confirmed 81-digit input for every accepted scan. Failed captures have a correction or retake path. |
| 5. AWS release | HTTPS web app and API | Infrastructure deploys repeatably, the Free plan subscription and cost controls are verified, and the measured estimate remains below the proposed $1/month budget for personal use. A physical phone can open the website in its browser, capture a puzzle, correct it and obtain the valid solution from AWS. Validate on iOS Safari and Android Chrome where devices are available, and document which devices were actually tested. |

The camera/OCR prototype can begin independently as soon as its input/output contract is agreed, since it does not depend on the F# solver. The milestones keep the original project usable while we solve the newer problems.

Phase 1 verification passed 297 automated tests, including all six known solutions, valid solutions for all 244 original pool puzzles, rule-level tests, bounded backtracking and packaged CLI invocation. Release coverage measured 100% line coverage in `Sudoku.Core` and 99.2% across the solver and CLI.

Phase 2 verification passed 332 automated tests, including 35 new API tests, all six sample solutions through HTTP, and all 244 pool puzzles within the API work limit. The local Kestrel server and official AWS .NET 10 Lambda runtime emulator both passed smoke tests. The emulator verified the published Linux x64 package, base64 request decoding, structured errors and a hard puzzle under the proposed 512 MB memory limit. The SAM template passed CloudFormation lint validation. No AWS resources are required for these checks.

Phase 3 verification passed 61 TypeScript unit tests and 24 production-build browser tests using the real local F# API, desktop Chromium and a touch-enabled Android phone emulation. All 332 .NET regression tests also passed. The phone and desktop layouts were inspected, including a narrow 320-pixel viewport check. Physical phone testing is planned for the camera and release phases.

Phase 4 implements rear-camera capture, native photo capture and file selection, automatic grid detection, manual corner adjustment, perspective correction, digit recognition and mandatory scan review. OpenCV.js and the trained printed-digit classifier run locally in the browser. The Tesseract.js prototype reached 84.2% occupied-digit accuracy, so the shipped classifier was trained on the separate v2 training split of the Wicht/Hennebert dataset. On 20 held-out real photos it reached 100% occupied-digit accuracy and 98.8% blank-cell accuracy, with 13 exact grids and 15 automatic crops. All 20 were confirmed correctly through the UI, including scans needing manual alignment or digit correction. The benchmark is documented in [web/tests/fixtures/photos/BENCHMARK.md](web/tests/fixtures/photos/BENCHMARK.md). Verification passed 74 TypeScript unit tests, 37 production-build browser tests (the desktop photo benchmark runs once) and all 332 .NET regression tests. Physical-phone camera and recognition performance on the hosted HTTPS application remains a Phase 5 release check.

## 9. Agreed direction and remaining implementation decisions

| Decision | Proposed starting point |
| --- | --- |
| Solver language | F# on .NET 10. |
| Fidelity | Close function-by-function port, with explicit fixes for correctness and termination. |
| Solver experience | Full solution first. A later release may explain individual reasoning steps or give hints. |
| Ambiguous puzzles | Return the first valid solution. Decide whether the app should explicitly detect multiple solutions. |
| Generation | Continue using the original puzzle pool. New puzzle construction and difficulty ratings are future enhancements. |
| Web UI | Lightweight TypeScript SPA in mobile browsers, with live camera capture, image selection and manual input. |
| Recognition | On-device OCR for printed 9×9 puzzles, followed by human review. |
| API | Modern JSON endpoints, with original routes retained if compatibility is desired. |
| AWS | On-demand Lambda + HTTP API + private S3/CloudFront Free plan, deployed with infrastructure as code. Design for $0 when allowances cover usage and less than $1/month at the assumed personal usage. Assess whether personal-only API access is useful to reduce unwanted traffic before release. |

Use the milestones as our implementation checklist. Revisit remaining implementation details as we learn from the port and prototype.
