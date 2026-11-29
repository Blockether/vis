#!/usr/bin/env node
// Refresh lint: an edit to a component file updates the page in place.
//
// Vite's Fast Refresh updates a `.tsx` module in place only when each export is a
// component or a primitive that keeps its value. Any other export (a helper function, a
// hook, an object, a context) makes the edit climb to the importers, and often reloads
// the page: the reader loses the open session, and the dev server runs hundreds of
// modules again. Put such values in a `.ts` module next to the component.
//
// `refresh-lint-baseline.json` lists the exports that broke this rule when the check
// started. The list only gets shorter: a new export fails, and a fixed one must leave it.
import { readFile, writeFile, glob } from 'node:fs/promises';
import path from 'node:path';
import process from 'node:process';

const ROOT = path.resolve(import.meta.dirname, '..');
const BASELINE = path.join(import.meta.dirname, 'refresh-lint-baseline.json');
// Test helpers never load in the dev page.
const SKIP = /\.(test|stories)\.tsx$|harness\.tsx$|(^|\/)test-[^/]*\.tsx$/;
const PASCAL = /^[A-Z][a-z0-9]/;
const PRIMITIVE = /^(-?\d[\d_.e]*|'[^'\n]*'|"[^"\n]*"|`[^`$]*`|true|false|null|undefined)\s*(as const\s*)?;/;
const COMPONENT = /^(memo|forwardRef|lazy|React\.memo|React\.forwardRef)\s*[(<]|^(async\s*)?\(|^(async\s+)?function\b/;

function badExports(source) {
  const names = [];
  for (const match of source.matchAll(/^export (?:async )?function\*? (\w+)/gm)) {
    if (!PASCAL.test(match[1])) names.push(match[1]);
  }
  for (const match of source.matchAll(/^export (?:const|let|var) (\w+)(?:\s*:[^=]+)?\s*=\s*/gm)) {
    const init = source.slice(match.index + match[0].length, match.index + match[0].length + 200);
    if (PASCAL.test(match[1]) ? !COMPONENT.test(init) : !PRIMITIVE.test(init)) names.push(match[1]);
  }
  for (const match of source.matchAll(/^export enum (\w+)/gm)) names.push(match[1]);
  for (const match of source.matchAll(/^export \{([^}]*)\}/gm)) {
    for (const part of match[1].split(',')) {
      const name = part.trim().split(/\s+as\s+/).at(-1);
      if (name && !part.trim().startsWith('type ') && !PASCAL.test(name)) names.push(name);
    }
  }
  if (/^export \* from/m.test(source)) names.push('*');
  return names;
}

const found = [];
for await (const entry of glob('src/**/*.tsx', { cwd: ROOT })) {
  if (SKIP.test(entry)) continue;
  const source = await readFile(path.join(ROOT, entry), 'utf8');
  for (const name of badExports(source)) found.push(`${entry}:${name}`);
}
found.sort();

if (process.argv.includes('--write-baseline')) {
  await writeFile(BASELINE, `${JSON.stringify(found, null, 2)}\n`);
  console.log(`refresh-lint: wrote ${found.length} baseline exports`);
  process.exit(0);
}

const baseline = new Set(JSON.parse(await readFile(BASELINE, 'utf8')));
const current = new Set(found);
const added = found.filter((item) => !baseline.has(item));
const fixed = [...baseline].filter((item) => !current.has(item));
for (const item of added) {
  console.error(`${item}: not a component; move it to a .ts module (Vite cannot Fast Refresh this file)`);
}
for (const item of fixed) console.error(`${item}: fixed; remove it from scripts/refresh-lint-baseline.json`);
if (added.length > 0 || fixed.length > 0) process.exit(1);
console.log(`refresh-lint: no new exports that break Fast Refresh (${baseline.size} in the baseline)`);
