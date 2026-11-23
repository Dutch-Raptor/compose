// @ts-check
import { defineConfig } from "astro/config";

// The site is fully static. compose-site-server serves the `dist` output.
export default defineConfig({
  output: "static",
  trailingSlash: "never",
  build: { format: "file" },
  vite: {
    // The language server runs in a module worker that imports the
    // wasm-bindgen glue, so workers must be bundled as ES modules.
    worker: { format: "es" },
    // Emit every asset, fonts included, as a file: the content security
    // policy does not allow `data:` URLs for fonts.
    build: { assetsInlineLimit: 0 },
    // Examples are read from the repository's `examples/` directory.
    server: { fs: { allow: [".."] } },
  },
});
