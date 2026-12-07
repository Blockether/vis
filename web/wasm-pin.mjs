// Record optimized module digests in their Worker entry scripts.
import { createHash } from "node:crypto";
import { appendFile, readFile, writeFile } from "node:fs/promises";
import { join } from "node:path";

const dir = process.argv[2];
async function pin(group, file) {
  const digest = createHash("sha256").update(await readFile(join(dir, group, file))).digest();
  return { url: `${file}?v=${digest.toString("hex")}`, integrity: `sha256-${digest.toString("base64")}` };
}
async function stamp(entry, mark, value) {
  const worker = join(dir, entry);
  const source = await readFile(worker, "utf8");
  if (source.split(mark).length !== 2) throw new Error(`Missing Wasm pin in ${entry}.`);
  await writeFile(worker, source.replace(mark, JSON.stringify(value)));
}
await stamp("turn-worker.js", "/* TURN_WASM_PIN */ null", await pin("turns", "vis_wasm_bg.wasm"));
await stamp("storage-worker.js", "/* STORE_WASM_PINS */ null", {
  storage: await pin("pkg", "browser_storage_bg.wasm"), yaml: await pin("pkg", "browser_yaml_bg.wasm"),
});
// A storage-only or boot-only change must install a new gateway Worker too.
const bundle = createHash("sha256")
  .update(await readFile(join(dir, "pkg/boot-assets.js")))
  .update(await readFile(join(dir, "storage-worker.js")))
  .update(await readFile(join(dir, "turn-worker.js")))
  .update(await readFile(join(dir, "worker.js")))
  .update(await readFile(join(dir, "worker-host.js"))).digest("hex");
await appendFile(join(dir, "router.js"), `\n// Gateway generation: ${bundle}\n`);
