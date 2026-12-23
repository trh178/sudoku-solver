import { expect, test } from "@playwright/test";
import { fileURLToPath } from "node:url";
import { isValidSolution } from "../../src/puzzle";

const puzzle = "000106503000500400009027080600400000840000056000002007030270900007001000904603000";
const photo = fileURLToPath(new URL("../fixtures/photos/image18.jpg", import.meta.url));

test("personal-site project opens the nested app and hints and solves a photo through the deployed AWS API", async ({ page, baseURL }) => {
  if (!baseURL) throw new Error("Expected the Sudoku app directory URL.");
  await page.goto(new URL("/", baseURL).href);
  const project = page.locator("#projects-grid .project-card").filter({
    has: page.getByRole("heading", { name: "Sudoku Solver", exact: true }),
  });
  await project.getByRole("link", { name: "Open app →", exact: true }).click();
  await expect(page).toHaveURL(baseURL);
  expect(await page.evaluate(() => window.isSecureContext && typeof navigator.mediaDevices?.getUserMedia === "function")).toBe(true);

  await page.getByRole("button", { name: "Scan puzzle", exact: true }).click();
  await page.getByRole("button", { name: "Start camera", exact: true }).click();
  await expect(page.getByRole("button", { name: "Capture photo", exact: true })).toBeEnabled({ timeout: 15_000 });
  await page.getByRole("button", { name: "Close", exact: true }).click();

  await page.getByRole("button", { name: "Scan puzzle", exact: true }).click();
  await page.locator("#scan-file-input").setInputFiles(photo);
  await expect(page.getByRole("button", { name: "Read puzzle", exact: true })).toBeEnabled({ timeout: 60_000 });
  await page.getByRole("button", { name: "Read puzzle", exact: true }).click();
  await expect(page.getByRole("heading", { name: "Review scan", exact: true })).toBeVisible({ timeout: 60_000 });

  const displayedLine = () => page.getByRole("gridcell").evaluateAll((cells) =>
    cells.map((cell) => cell.getAttribute("data-digit")).join(""));
  expect(await displayedLine()).toBe(puzzle);
  await expect(page.getByRole("button", { name: "Solve puzzle", exact: true })).toBeDisabled();
  await expect(page.getByRole("button", { name: "Get hint", exact: true })).toBeDisabled();
  await page.getByRole("button", { name: "Confirm puzzle", exact: true }).click();

  const hintResponse = page.waitForResponse((response) => response.request().method() === "POST" && new URL(response.url()).pathname === "/hint");
  await page.getByRole("button", { name: "Get hint", exact: true }).click();
  const hint = await hintResponse;
  expect(new URL(hint.url()).hostname).toMatch(/\.execute-api\.[^.]+\.amazonaws\.com$/);
  expect(hint.status()).toBe(200);
  await expect(page.getByRole("status")).toContainText("Hint:");
  const hinted = await displayedLine();
  expect([...puzzle].filter((digit, index) => digit !== hinted[index])).toEqual(["0"]);

  const solveResponse = page.waitForResponse((response) => response.request().method() === "POST" && new URL(response.url()).pathname === "/solve");
  await page.getByRole("button", { name: "Solve puzzle", exact: true }).click();
  const response = await solveResponse;
  expect(new URL(response.url()).hostname).toMatch(/\.execute-api\.[^.]+\.amazonaws\.com$/);
  expect(response.status()).toBe(200);
  await expect(page.getByRole("heading", { name: "Solution", exact: true })).toBeVisible();
  expect(isValidSolution(hinted, await displayedLine())).toBe(true);
});
