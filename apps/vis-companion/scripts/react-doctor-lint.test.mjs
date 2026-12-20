import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { expect, it } from 'vitest';

const finding = {
  normalizedFilePath: 'src/Example.tsx', plugin: 'react-doctor', rule: 'some-rule',
  fingerprint: 'source', severity: 'warning', line: 42, column: 7, message: 'A new warning.',
};

function check({ diagnostics = [], project = {}, report = {}, output, exitCode = 0 } = {}) {
  const root = mkdtempSync(path.join(tmpdir(), 'vis-doctor-lint-'));
  try {
    const scripts = path.join(root, 'scripts');
    const doctor = path.join(root, 'node_modules', 'react-doctor');
    mkdirSync(scripts);
    mkdirSync(doctor, { recursive: true });
    writeFileSync(path.join(doctor, 'package.json'), '{"exports":"./cli.mjs"}');
    const scan = {
      schemaVersion: 3, mode: 'full', ok: true, reactDetected: true,
      projects: [{
        complete: true, skippedChecks: [], analyzedFileCount: 2, scannedFileCount: 2,
        diagnostics, ...project,
      }],
      diagnostics,
      summary: {
        totalDiagnosticCount: diagnostics.length,
        errorCount: diagnostics.filter((entry) => entry.severity === 'error').length,
        warningCount: diagnostics.filter((entry) => entry.severity === 'warning').length,
      },
      ...report,
    };
    writeFileSync(path.join(doctor, 'cli.mjs'),
      `console.log(${JSON.stringify(output ?? JSON.stringify(scan))}); process.exitCode = ${exitCode};`);
    const script = path.join(scripts, 'react-doctor-lint.mjs');
    copyFileSync(new URL('./react-doctor-lint.mjs', import.meta.url), script);
    return spawnSync(process.execPath, [script], { cwd: root, encoding: 'utf8' });
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
}

it('accepts a complete scan with no findings', () => {
  const result = check();
  expect(result.status).toBe(0);
  expect(result.stdout).toContain('2 files checked');
});

it('fails on a partial report even if the scanner exits successfully', () => {
  const result = check({ project: {
    complete: false, skippedChecks: ['lint'], skippedCheckReasons: { lint: 'Plugin crashed.' },
  } });
  expect(result.status).toBe(1);
  expect(result.stderr).toContain('Plugin crashed.');
});

it.each(['warning', 'error'])('rejects a single %s', (severity) => {
  const result = check({ diagnostics: [{ ...finding, severity }] });
  expect(result.status).toBe(1);
  expect(result.stderr).toContain('src/Example.tsx:42:7 [react-doctor/some-rule] A new warning.');
});

it('reports every occurrence even when the source fingerprint repeats', () => {
  const result = check({ diagnostics: [finding, { ...finding, line: 43 }] });
  expect(result.status).toBe(1);
  expect(result.stderr).toContain('src/Example.tsx:42:7');
  expect(result.stderr).toContain('src/Example.tsx:43:7');
});

it.each([
  { exitCode: 1 },
  { output: 'invalid JSON' },
  { report: { schemaVersion: 2 } },
  { report: { mode: 'diff' } },
  { report: { ok: false } },
  { report: { reactDetected: false } },
  { report: { projects: [] } },
  { report: { summary: { totalDiagnosticCount: 1 } } },
  { report: { summary: { totalDiagnosticCount: 0, errorCount: 0, warningCount: 1 } } },
  { project: { diagnostics: [finding] } },
  { project: { skippedChecks: ['lint'] } },
  { project: { analyzedFileCount: 0, scannedFileCount: 0 } },
  { project: { analyzedFileCount: 1, scannedFileCount: 2 } },
])('rejects an incomplete or inconsistent scan %j', (options) => {
  expect(check(options).status).toBe(1);
});
