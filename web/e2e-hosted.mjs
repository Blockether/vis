// Run the hosted browser-to-native fixture with the locked runtime package.
import { execFileSync } from "node:child_process";
import { hosted } from "./browser-hosted.mjs";

if (!process.env.VIS_BROWSER_RUNTIME_PACKAGES || !process.env.VIS_BROWSER_NATIVE_RESOURCES) {
  const [packages, resources] = execFileSync("bin/golden", ["stage", "--paths"], {encoding:"utf8"}).trimEnd().split("\n");
  if (!packages || !resources) throw new Error("Run bin/golden stage before the hosted end-to-end check.");
  process.env.VIS_BROWSER_RUNTIME_PACKAGES ||= packages;
  process.env.VIS_BROWSER_NATIVE_RESOURCES ||= resources;
}
const packages = process.env.VIS_BROWSER_RUNTIME_PACKAGES;
const binary = process.env.VIS_BROWSER_SNAPSHOT_NATIVE ?? "target/release/vis-micro";
await hosted({packages,binary});
