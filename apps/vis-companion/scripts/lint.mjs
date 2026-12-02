#!/usr/bin/env node
// Run every lint check at the same time. Each check keeps its own output; the
// command fails when one check fails.
import { spawn } from 'node:child_process';

const CHECKS = ['react-compiler-lint', 'react-doctor-lint', 'surface-lint', 'refresh-lint'];

const results = await Promise.all(
  CHECKS.map(
    (check) =>
      new Promise((resolve) => {
        const child = spawn(process.execPath, [new URL(`./${check}.mjs`, import.meta.url).pathname], {
          stdio: ['ignore', 'pipe', 'pipe'],
        });
        let output = '';
        child.stdout.on('data', (chunk) => (output += chunk));
        child.stderr.on('data', (chunk) => (output += chunk));
        child.on('close', (code) => resolve({ check, code, output }));
      }),
  ),
);
for (const { output } of results) process.stdout.write(output);
const failed = results.filter(({ code }) => code !== 0).map(({ check }) => check);
if (failed.length) {
  console.error(`lint: failed in ${failed.join(', ')}`);
  process.exit(1);
}
