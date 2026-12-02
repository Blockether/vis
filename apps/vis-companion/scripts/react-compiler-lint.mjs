#!/usr/bin/env node
// Check React Compiler diagnostics and compilation skips.
//
// `npm run lint` runs the compiler's full static analysis over every file under
// `src/` — including files the bundle graph never reaches, which a build-time
// pass would silently skip — and fails on any real Rules-of-React diagnostic
// (invalid JS/React, unpreservable manual memoization, bad config).
//
// A `Todo`/`Hint` diagnostic means the compiler cannot lower some syntax (e.g.
// `try/finally`) and ships that function without memoization, silently. The
// build still passes, so this lint counts each such skip in shipped code.
// `react-compiler-skips.json` lists the skips when the check started. The list
// only gets shorter: a new skip fails, and a fixed one must leave it. A Babel
// that the compiler does not support (Babel 8 skipped every component with a
// default prop) shows here as hundreds of new skips.
import { transformAsync } from '@babel/core';
import { readFile, writeFile } from 'node:fs/promises';
import { glob } from 'node:fs/promises';
import path from 'node:path';
import process from 'node:process';

const ROOT = path.resolve(import.meta.dirname, '..');
const BASELINE = path.join(import.meta.dirname, 'react-compiler-skips.json');
const SKIP_SEVERITIES = new Set(['Todo', 'Hint']);
// Tests and stories never ship, so their skips cost nothing.
const UNSHIPPED = /\.(test|stories)\.tsx?$/;

/** Diagnostics collected across every file, in discovery order. */
const failures = [];
/** `file:function` of each function the compiler skipped in shipped code. */
const skips = new Set();
const sources = new Map();

/** The name of the function that starts on `line`, as the baseline keys it. */
function functionName(source, line) {
  const text = source.split('\n')[line - 1] ?? '';
  const match = /function\*?\s+(\w+)|(?:const|let)\s+(\w+)\s*[:=]|^\s*(\w+)\s*\(/.exec(text);
  return match?.slice(1).find(Boolean) ?? `line ${line}`;
}

/** Compiler logger: a skip goes to the ratchet, every other CompileError fails. */
const logger = {
  logEvent(filename, event) {
    if (event?.kind !== 'CompileError') return;
    const detail = event.detail;
    const severity = detail?.severity ?? detail?.reason ?? 'Error';
    if (SKIP_SEVERITIES.has(severity)) {
      const file = path.relative(ROOT, filename);
      if (!UNSHIPPED.test(file)) skips.add(`${file}:${functionName(sources.get(filename), event.fnLoc?.start?.line)}`);
      return;
    }
    failures.push({
      file: path.relative(ROOT, filename ?? '<unknown>'),
      severity,
      message: detail?.toString?.() ?? String(detail),
    });
  },
};

async function lintFile(file) {
  const source = await readFile(file, 'utf8');
  sources.set(file, source);
  try {
    await transformAsync(source, {
      filename: file,
      babelrc: false,
      configFile: false,
      parserOpts: {
        plugins: file.endsWith('.tsx') ? ['typescript', 'jsx'] : ['typescript'],
        sourceType: 'module',
      },
      plugins: [['babel-plugin-react-compiler', { target: '19', logger }]],
    });
  } catch (cause) {
    failures.push({
      file: path.relative(ROOT, file),
      severity: 'Fatal',
      message: String(cause?.message ?? cause),
    });
  }
}

const files = [];
for await (const entry of glob('src/**/*.{ts,tsx}', { cwd: ROOT })) {
  files.push(path.join(ROOT, entry));
}
files.sort();
await Promise.all(files.map(lintFile));

const found = [...skips].sort();
if (process.argv.includes('--write-baseline')) {
  await writeFile(BASELINE, `${JSON.stringify(found, null, 2)}\n`);
  console.log(`react-compiler: wrote ${found.length} baseline skips`);
  process.exit(0);
}
const baseline = new Set(JSON.parse(await readFile(BASELINE, 'utf8')));
for (const item of found.filter((skip) => !baseline.has(skip))) {
  failures.push({ file: item, severity: 'Skipped', message: 'the compiler ships this function without memoization' });
}
for (const item of [...baseline].filter((skip) => !skips.has(skip))) {
  failures.push({ file: item, severity: 'Fixed', message: 'remove it from scripts/react-compiler-skips.json' });
}

if (failures.length === 0) {
  console.log(`react-compiler: ${files.length} files clean (${baseline.size} skips in the baseline)`);
  process.exit(0);
}

for (const failure of failures) {
  console.error(`\n${failure.file} [${failure.severity}]\n${failure.message}`);
}
console.error(`\nreact-compiler: ${failures.length} problem(s) in ${files.length} files`);
process.exit(1);
