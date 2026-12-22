import { defineConfig, devices } from "@playwright/test";

export default defineConfig({
  testDir: "./tests/e2e",
  use: {
    baseURL: "http://127.0.0.1:5174",
    trace: "retain-on-failure",
  },
  projects: [
    { name: "desktop", use: { ...devices["Desktop Chrome"], viewport: { width: 1280, height: 900 } } },
    { name: "phone", use: { ...devices["Pixel 7"] } },
  ],
  webServer: [
    {
      name: "Sudoku API",
      command: "dotnet run --project ../src/Sudoku.Api --configuration Release -- --urls http://127.0.0.1:5081",
      url: "http://127.0.0.1:5081/generate",
      timeout: 120_000,
      reuseExistingServer: false,
    },
    {
      name: "Sudoku web",
      command: "npm run build && npm run preview -- --port 5174",
      url: "http://127.0.0.1:5174",
      env: { SUDOKU_API_PROXY_TARGET: "http://127.0.0.1:5081", VITE_API_BASE_URL: "/api" },
      timeout: 60_000,
      reuseExistingServer: false,
    },
  ],
});
