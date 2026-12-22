import { defineConfig } from "vitest/config";
import { viteStaticCopy } from "vite-plugin-static-copy";

export default defineConfig({
  plugins: [viteStaticCopy({ targets: [
    { src: "node_modules/@techstark/opencv-js/dist/opencv.js", dest: "ocr", rename: { stripBase: true } },
    { src: "node_modules/@techstark/opencv-js/LICENSE", dest: "ocr/notices", rename: { stripBase: true, name: "opencv-LICENSE" } },
  ] })],
  server: {
    host: "127.0.0.1",
    port: 5173,
    strictPort: true,
    proxy: {
      "/api": {
        target: process.env.SUDOKU_API_PROXY_TARGET ?? "http://127.0.0.1:5080",
        changeOrigin: true,
        rewrite: (path) => path.replace(/^\/api(?=\/|$)/, ""),
      },
    },
  },
  preview: {
    host: "127.0.0.1",
    port: 4173,
    strictPort: true,
  },
  test: {
    include: ["tests/unit/*.test.ts"],
  },
});
