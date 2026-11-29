#!/usr/bin/env node
// Surface lint: one design language for the app.
//
// The app is flat. Structure uses 1px `edge` lines, controls use 1px `field-edge`,
// a selected thing is filled, and only a floating layer casts `shadow-float`.
// This check fails on the utilities that broke that rule before: soft shadows,
// 2px and 4px borders and rounded corners. A line that must keep one (a camera
// viewfinder) ends with the comment `surface-lint: allow <reason>`.
import { readFile, glob } from 'node:fs/promises';
import path from 'node:path';
import process from 'node:process';

const ROOT = path.resolve(import.meta.dirname, '..');
const FORBIDDEN = [
  [/^shadow(-(sm|md|lg|xl|2xl|inner|none|project))?$/, 'elevation is `shadow-float` on a floating layer only'],
  [/^border(-[trblxy])?-[248]$/, 'a line is 1px'],
  [/^rounded(-(xs|sm|md|lg|xl|2xl|3xl|4xl))?$/, 'corners are square'],
  [/^rounded-[trblse]{1,2}(-(xs|sm|md|lg|xl|2xl|3xl))?$/, 'corners are square'],
];
// Comments, then string and template literals. A class list lives in a literal.
const LEXEME = /(\/\/[^\n]*|\/\*[\s\S]*?\*\/)|('(?:\\.|[^'\\\n])*'|"(?:\\.|[^"\\\n])*"|`(?:\\.|[^`\\])*`)/g;

const failures = [];

function lineOf(source, index) {
  return source.slice(0, index).split('\n').length;
}

async function lintFile(file) {
  const source = await readFile(file, 'utf8');
  const lines = source.split('\n');
  for (const match of source.matchAll(LEXEME)) {
    if (!match[2]) continue;
    const literal = match[2].slice(1, -1).replace(/\$\{/g, ' ').replace(/}/g, ' ');
    // One bare word is data, such as the canvas shape 'rounded', not a class list.
    if (/^(rounded|shadow)$/.test(literal.trim())) continue;
    for (const token of literal.split(/\s+/)) {
      const utility = token.split(':').at(-1).replace(/^!/, '');
      const rule = FORBIDDEN.find(([pattern]) => pattern.test(utility));
      if (!rule) continue;
      const line = lineOf(source, match.index + match[2].indexOf(token));
      if (lines[line - 1].includes('surface-lint: allow')) continue;
      failures.push(`${path.relative(ROOT, file)}:${line}: \`${token}\`: ${rule[1]}`);
    }
  }
}

const files = [];
for await (const entry of glob('src/**/*.{ts,tsx}', { cwd: ROOT })) {
  if (!/\.(test|stories)\.tsx?$/.test(entry) && !entry.endsWith('.d.ts')) files.push(path.join(ROOT, entry));
}
files.sort();
await Promise.all(files.map(lintFile));

if (failures.length === 0) {
  console.log(`surface-lint: ${files.length} files clean`);
  process.exit(0);
}
console.error(failures.join('\n'));
console.error(`\nsurface-lint: ${failures.length} problem(s)`);
process.exit(1);
