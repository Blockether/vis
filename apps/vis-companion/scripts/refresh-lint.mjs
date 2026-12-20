#!/usr/bin/env node
import { glob, readFile } from 'node:fs/promises';
import path from 'node:path';
import { badExports } from './refresh-exports.mjs';

const root = path.resolve(import.meta.dirname, '..');
// Test helpers never load in the dev page.
const skip = /\.test\.tsx$|harness\.tsx$|(^|\/)test-[^/]*\.tsx$/;
const findings = [];
let files = 0;
for await (const entry of glob('src/**/*.tsx', { cwd: root })) {
  if (skip.test(entry)) continue;
  const source = await readFile(path.join(root, entry), 'utf8');
  for (const name of badExports(source, entry)) findings.push(`${entry}:${name}`);
  files++;
}
if (!files) throw new Error('refresh-lint: no TSX files found');
for (const item of findings.sort()) {
  console.error(`${item}: Fast Refresh needs a component or stable literal. Move other values to a .ts module.`);
}
if (findings.length) process.exitCode = 1;
else console.log(`refresh-lint: ${files} files checked, no findings`);
