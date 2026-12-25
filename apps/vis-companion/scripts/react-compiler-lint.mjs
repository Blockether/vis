#!/usr/bin/env node
// Compile each source file as the app build does. Fail on a broken rule of React, and on a function
// that the compiler left as it is: the build says nothing about such a function.
import { glob, readFile } from 'node:fs/promises';
import path from 'node:path';
import { transform } from 'oxc-transform-react';
import { REACT_COMPILER } from './react-compiler.ts';

const ROOT = path.resolve(import.meta.dirname, '..');
const reactCompiler = { ...REACT_COMPILER, panicThreshold: 'none', reportDiagnostics: true, reportCompilationOutcomes: true };

async function lintFile(file) {
  const source = await readFile(path.join(ROOT, file), 'utf8');
  const { errors, compilationOutcomes = [] } = await transform(file, source, { reactCompiler });
  if (errors.length) return errors.map((error) => `${file}\n${error.codeframe || error.message}`);
  return compilationOutcomes.filter(({ kind }) => kind !== 'compiled').map(({ start, kind, reason }) =>
    `${file}:${source.slice(0, start).split('\n').length} function ${kind}: ${reason}`);
}

const files = await Array.fromAsync(glob('src/**/*.{ts,tsx}', { cwd: ROOT }));
if (!files.length) throw new Error('No compiler inputs found');
const problems = (await Promise.all(files.sort().map(lintFile))).flat();
if (problems.length) {
  console.error(`${problems.join('\n\n')}\n\nreact-compiler: ${problems.length} problem(s) in ${files.length} files`);
  process.exit(1);
}
console.log(`react-compiler: ${files.length} files clean`);
