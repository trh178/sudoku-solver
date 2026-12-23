import { defineConfig, devices } from "@playwright/test";

const baseURL = process.env.SUDOKU_DEPLOYED_URL;
if (!baseURL) throw new Error("Set SUDOKU_DEPLOYED_URL to the deployed HTTPS site URL.");
const url = new URL(baseURL);
const loopbackPreview = process.env.SUDOKU_LOCAL_PREVIEW === "1" && url.protocol === "http:"
  && ["localhost", "127.0.0.1"].includes(url.hostname);
if (url.protocol !== "https:" && !loopbackPreview) {
  throw new Error("The deployed browser test requires an HTTPS site, or an explicit loopback preview.");
}
if (url.search || url.hash) throw new Error("Use the application's directory URL, without a query or fragment.");
if (!url.pathname.endsWith("/")) url.pathname += "/";

export default defineConfig({
  testDir: "./tests/deployed",
  timeout: 120_000,
  workers: 1,
  use: {
    ...devices["Pixel 7"],
    baseURL: url.href,
    browserName: "chromium",
    launchOptions: {
      args: ["--use-fake-device-for-media-stream", "--use-fake-ui-for-media-stream"],
    },
    trace: "retain-on-failure",
  },
});
