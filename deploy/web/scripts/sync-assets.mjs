import { copyFileSync, mkdirSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const repoRoot = resolve(here, "../../..");
const srcDir = resolve(repoRoot, "resources/public");
const destDir = resolve(here, "../public/assets");

mkdirSync(destDir, { recursive: true });

for (const file of ["style.css", "game.js"]) {
  copyFileSync(resolve(srcDir, file), resolve(destDir, file));
}

console.log(`Synced static assets to ${destDir}`);
