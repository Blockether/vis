#!/usr/bin/env node
import { spawnSync } from 'node:child_process';
import { readFileSync, writeFileSync } from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const ROOT = path.resolve(import.meta.dirname, '..');
const BASELINE = new URL('./react-doctor-baseline.json', import.meta.url);
const update = process.argv[2] === '--update-baseline';
const cli = fileURLToPath(import.meta.resolve('react-doctor'));
const scan = spawnSync(process.execPath, [
  cli, '.', '--lint', '--no-supply-chain', '--no-score', '--no-cache',
  '--blocking', 'none', '--json-compact', '--json', '--yes',
], { cwd: ROOT, encoding: 'utf8', maxBuffer: 8 * 1024 * 1024 });

if (scan.status !== 0 || scan.error) {
  console.error('react-doctor: could not run the scan', scan.error ?? scan.stderr);
  process.exit(1);
}

let report;
try {
  report = JSON.parse(scan.stdout);
} catch {
  console.error('react-doctor: expected a JSON report');
  process.exit(1);
}
const [project] = report?.projects ?? [];
// The CLI can exit 0 with a partial report after the lint plugin crashes.
if (report?.schemaVersion !== 3 || report.mode !== 'full' || !report.ok || !report.reactDetected ||
    report.projects?.length !== 1 || !project?.complete || project.skippedChecks?.length !== 0 ||
    !(project.analyzedFileCount > 0) || project.analyzedFileCount !== project.scannedFileCount ||
    !Array.isArray(report.diagnostics) || report.diagnostics.length !== report.summary?.totalDiagnosticCount) {
  console.error('react-doctor: scan did not complete', report?.error ?? project?.skippedCheckReasons ?? '');
  process.exit(1);
}

// A source fingerprint stays the same when unrelated lines move. Count repeats separately.
const baseline = JSON.parse(readFileSync(BASELINE, 'utf8'));
const remaining = new Map(Object.entries(baseline));
const current = new Map();
const additions = [];
for (const finding of report.diagnostics) {
  const { normalizedFilePath, plugin, rule, fingerprint, line, column, message } = finding;
  if (!normalizedFilePath || !plugin || !rule || !fingerprint) {
    console.error('react-doctor: finding has no source fingerprint', finding.id);
    process.exit(1);
  }
  const key = `${normalizedFilePath} ${plugin}/${rule} ${fingerprint}`;
  current.set(key, (current.get(key) ?? 0) + 1);
  const count = remaining.get(key) ?? 0;
  if (count > 1) remaining.set(key, count - 1);
  else if (count === 1) remaining.delete(key);
  else {
    console.error(`${normalizedFilePath}:${line}:${column} [${plugin}/${rule}] ${message}`);
    additions.push(key);
  }
}

if (update) {
  // Refresh fingerprints only within a file and rule that lost a finding.
  // Review the printed additions and the diff before committing the update.
  const groupOf = (key) => key.slice(0, key.lastIndexOf(' '));
  const removedByGroup = new Map();
  for (const [key, count] of remaining) {
    const group = groupOf(key);
    removedByGroup.set(group, (removedByGroup.get(group) ?? 0) + count);
  }
  for (const key of additions) {
    const group = groupOf(key);
    const count = removedByGroup.get(group) ?? 0;
    if (!count) {
      console.error(`react-doctor: baseline update would add a finding for ${group}`);
      process.exit(1);
    }
    removedByGroup.set(group, count - 1);
  }
  const sorted = [...current.keys()].sort().map((key) => [key, current.get(key)]);
  writeFileSync(BASELINE, `${JSON.stringify(Object.fromEntries(sorted), null, 2)}\n`);
  console.log(`react-doctor: baseline updated (${report.diagnostics.length} findings)`);
  process.exit(0);
}

for (const [key, count] of remaining) {
  console.error(`react-doctor: remove ${count} fixed finding(s) from ${path.basename(BASELINE.pathname)}: ${key}`);
}
if (additions.length || remaining.size) process.exit(1);
console.log(`react-doctor: ${project.analyzedFileCount} files checked (${report.diagnostics.length} findings in the baseline)`);
