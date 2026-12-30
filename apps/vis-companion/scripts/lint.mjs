#!/usr/bin/env node
// Run every lint check at the same time. Each check keeps its own output; the
// command fails when one check fails.
import { spawn } from 'node:child_process';

const CHECKS = ['policy-lint', 'component-lint', 'design-lint', 'react-compiler-lint', 'surface-lint', 'refresh-lint', 'start-chunk-lint'];

const results = await Promise.all(
  CHECKS.map(
    (check) =>
      new Promise((resolve) => {
        const args = check === 'design-lint'
          ? ['node_modules/vitest/vitest.mjs', 'run', '--project', 'unit', 'src/layout.test.ts', 'src/tokens.test.ts',
              'src/typography.test.ts', 'src/colors.test.ts', 'src/icon-controls.test.ts', 'src/theme-surfaces.test.ts',
              'src/design/tokens.test.ts', 'src/components/Button/Button.test.tsx']
          : [new URL(`./${check}.${check === 'component-lint' ? 'ts' : 'mjs'}`, import.meta.url).pathname];
        const child = spawn(process.execPath, args, {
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
