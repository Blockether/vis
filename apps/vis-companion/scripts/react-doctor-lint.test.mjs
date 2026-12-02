import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { expect, it } from 'vitest';

const finding = {
  normalizedFilePath: 'src/Example.tsx', plugin: 'react-doctor', rule: 'some-rule',
  fingerprint: 'source', severity: 'warning', line: 42, column: 7, message: 'A new warning.',
};
const key = 'src/Example.tsx react-doctor/some-rule source';

function check({ diagnostics = [], complete = true, baseline = {}, update = false } = {}) {
  const root = mkdtempSync(path.join(tmpdir(), 'vis-doctor-lint-'));
  try {
    const scripts = path.join(root, 'scripts');
    const doctor = path.join(root, 'node_modules', 'react-doctor');
    mkdirSync(scripts);
    mkdirSync(doctor, { recursive: true });
    writeFileSync(path.join(doctor, 'package.json'), '{"exports":"./cli.mjs"}');
    const report = {
      schemaVersion: 3, mode: 'full', ok: true, reactDetected: true,
      projects: [{
        complete, skippedChecks: complete ? [] : ['lint'],
        skippedCheckReasons: complete ? undefined : { lint: 'Plugin crashed.' },
        analyzedFileCount: complete ? 1 : 0, scannedFileCount: 1,
      }],
      diagnostics, summary: { totalDiagnosticCount: diagnostics.length },
    };
    writeFileSync(path.join(doctor, 'cli.mjs'), `console.log(JSON.stringify(${JSON.stringify(report)}));`);
    const baselinePath = path.join(scripts, 'react-doctor-baseline.json');
    writeFileSync(baselinePath, JSON.stringify(baseline));
    const script = path.join(scripts, 'react-doctor-lint.mjs');
    copyFileSync(new URL('./react-doctor-lint.mjs', import.meta.url), script);
    const args = update ? [script, '--update-baseline'] : [script];
    const result = spawnSync(process.execPath, args, { cwd: root, encoding: 'utf8' });
    return { ...result, baseline: JSON.parse(readFileSync(baselinePath, 'utf8')) };
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
}

it('fails on a partial report even if the scanner exits successfully', () => {
  const result = check({ complete: false });
  expect(result.status).toBe(1);
  expect(result.stderr).toContain('Plugin crashed.');
});

it('fails when the scan finds another instance of a known warning', () => {
  const result = check({ baseline: { [key]: 1 }, diagnostics: [finding, { ...finding, line: 43 }] });
  expect(result.status).toBe(1);
  expect(result.stderr).toContain('src/Example.tsx:43:7 [react-doctor/some-rule]');
});

it('requires removal of fixed findings from the baseline', () => {
  const result = check({ baseline: { [key]: 1 } });
  expect(result.status).toBe(1);
  expect(result.stderr).toContain('remove 1 fixed finding');
});

it('accepts a known finding after it moves to another line', () => {
  expect(check({ baseline: { [key]: 1 }, diagnostics: [finding] }).status).toBe(0);
});

it('removes fixed findings and updates fingerprints for the same file and rule', () => {
  const result = check({
    update: true,
    baseline: { [key]: 2 },
    diagnostics: [{ ...finding, fingerprint: 'changed' }],
  });
  expect(result.status).toBe(0);
  expect(result.baseline).toEqual({ 'src/Example.tsx react-doctor/some-rule changed': 1 });
});

it('does not replace a fixed finding with one in another file', () => {
  const baseline = { [key]: 1 };
  const result = check({
    update: true,
    baseline,
    diagnostics: [{ ...finding, normalizedFilePath: 'src/Other.tsx' }],
  });
  expect(result.status).toBe(1);
  expect(result.baseline).toEqual(baseline);
});
