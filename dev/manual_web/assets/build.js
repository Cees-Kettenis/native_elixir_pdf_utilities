import { build } from "esbuild";
import { cp, mkdir } from "node:fs/promises";

const outdir = "priv/static/build";
await mkdir(outdir, { recursive: true });
await build({
  entryPoints: ["assets/app.js"],
  bundle: true,
  splitting: true,
  format: "esm",
  outdir,
  minify: true,
  loader: { ".html": "text" },
  legalComments: "linked",
});

const pdf = "node_modules/pdfjs-dist";
await cp(pdf + "/legacy/build/pdf.worker.min.mjs", outdir + "/pdf.worker.mjs");
for (const dir of ["cmaps", "standard_fonts", "wasm", "iccs"]) {
  await cp(pdf + "/" + dir, outdir + "/" + dir, { recursive: true });
}
await cp("node_modules/@fontsource-variable/inter/files/inter-latin-wght-normal.woff2", outdir + "/inter.woff2");
await cp("node_modules/@fontsource-variable/inter/LICENSE", outdir + "/inter-license.txt");
