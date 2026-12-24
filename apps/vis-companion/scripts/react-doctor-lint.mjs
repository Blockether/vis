#!/usr/bin/env node
import { spawnSync } from 'node:child_process';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const ROOT = path.resolve(import.meta.dirname, '..');
const cli = fileURLToPath(import.meta.resolve('react-doctor'));
// Read the full report even on warnings. The wrapper rejects every finding below.
// The cache compares file contents: 0.2 s instead of 5 s. CI always scans each file.
const scan = spawnSync(process.execPath, [
  cli, '.', '--lint', '--no-supply-chain', '--no-score', ...(process.env.CI ? ['--no-cache'] : []),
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
const project = report?.projects?.[0];
// The CLI can exit 0 with a partial report after the lint plugin crashes.
if (report?.schemaVersion !== 3 || report.mode !== 'full' || report.ok !== true || report.reactDetected !== true ||
    !Array.isArray(report.projects) || report.projects.length !== 1 || project?.complete !== true ||
    !Array.isArray(project.skippedChecks) || project.skippedChecks.length !== 0 ||
    !Number.isInteger(project.analyzedFileCount) || project.analyzedFileCount <= 0 ||
    project.analyzedFileCount !== project.scannedFileCount ||
    !Array.isArray(report.diagnostics) || !Array.isArray(project.diagnostics) ||
    project.diagnostics.length !== report.diagnostics.length ||
    report.diagnostics.length !== report.summary?.totalDiagnosticCount ||
    report.diagnostics.length !== report.summary.errorCount + report.summary.warningCount) {
  console.error('react-doctor: scan did not complete', report?.error ?? project?.skippedCheckReasons ?? '');
  process.exit(1);
}

for (const finding of report.diagnostics) {
  const { normalizedFilePath, plugin, rule, line, column, message } = finding;
  console.error(`${normalizedFilePath}:${line}:${column} [${plugin}/${rule}] ${message}`);
}
if (report.diagnostics.length > 0) process.exit(1);
console.log(`react-doctor: ${project.analyzedFileCount} files checked, no findings`);
